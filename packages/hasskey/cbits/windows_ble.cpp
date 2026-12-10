// OS access only: receive BLE advertisements through WinRT and hand the raw
// PXP service data to Haskell. No PXP processing happens here.
#include "windows_ble.h"

#include <windows.h>

#include <winrt/Windows.Devices.Bluetooth.Advertisement.h>
#include <winrt/Windows.Devices.Bluetooth.h>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.Storage.Streams.h>
#include <winrt/base.h>

#include <algorithm>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <cstring>
#include <deque>
#include <iterator>
#include <memory>
#include <mutex>
#include <new>
#include <system_error>
#include <thread>
#include <vector>

namespace {

using winrt::Windows::Devices::Bluetooth::Advertisement::
    BluetoothLEAdvertisementDataSection;
using winrt::Windows::Devices::Bluetooth::Advertisement::
    BluetoothLEAdvertisementReceivedEventArgs;
using winrt::Windows::Devices::Bluetooth::Advertisement::
    BluetoothLEAdvertisementWatcher;
using winrt::Windows::Devices::Bluetooth::Advertisement::BluetoothLEScanningMode;
using winrt::Windows::Storage::Streams::DataReader;

constexpr int32_t kAdvertisementAvailable = 1;
constexpr int32_t kScanTimedOut = 2;
constexpr int32_t kScannerStopped = 3;
constexpr size_t kMaximumQueuedAdvertisements = 64;
// One AD structure carries at most 254 bytes after its type byte, so the
// service data after the shortest (2-byte) UUID is at most 252 bytes.
constexpr size_t kMaximumServiceData = 252;
constexpr uint8_t kServiceData16BitUuid = 0x16;
constexpr uint8_t kServiceData128BitUuid = 0x21;

// Phones advertise 0000fff9-... as the 16-bit UUID 0xFFF9 (a 128-bit UUID
// plus 20 bytes would not fit a legacy advertisement); accept both forms.
constexpr uint8_t kPxpServiceUuid16LittleEndian[2] = {0xf9, 0xff};
constexpr uint8_t kPxpServiceUuid128LittleEndian[16] = {
    0xf9, 0xff, 0x00, 0x00, 0x00, 0x00, 0x00, 0x10,
    0x80, 0x00, 0x00, 0x80, 0x5f, 0x9b, 0x34, 0xfb,
};

// Length of the PXP UUID prefix in this section, or 0 if it is not PXP.
template <size_t N>
size_t pxpPrefix(std::vector<uint8_t> const &data,
                 uint8_t const (&uuid)[N]) noexcept {
  return data.size() >= N && data.size() - N <= kMaximumServiceData &&
                 std::equal(std::begin(uuid), std::end(uuid), data.begin())
             ? N
             : 0;
}

struct Advertisement {
  std::vector<uint8_t> service_data;
  uint64_t address = 0;
  uint8_t address_type = 0;
};

// Shared by the scanner handle, the worker thread and every WinRT callback.
// A callback may still be running after its event registration is revoked,
// so it holds its own reference and the state outlives it.
struct ScannerState {
  std::mutex mutex;
  std::condition_variable changed;
  std::deque<Advertisement> advertisements;
  int32_t startup_result = S_OK;
  int32_t worker_error = S_OK;
  bool startup_complete = false;
  bool stop_requested = false;
  bool worker_finished = false;
};

}  // namespace

struct HasskeyBLEScanner {
  std::shared_ptr<ScannerState> state;
  std::thread worker;
};

namespace {

void setWorkerFailure(ScannerState &state, int32_t result) noexcept {
  {
    std::lock_guard<std::mutex> lock(state.mutex);
    if (!state.startup_complete) {
      state.startup_result = result;
      state.startup_complete = true;
    } else if (state.worker_error == S_OK) {
      state.worker_error = result;
    }
  }
  state.changed.notify_all();
}

void receiveAdvertisement(
    ScannerState &state,
    BluetoothLEAdvertisementReceivedEventArgs const &arguments) noexcept {
  try {
    auto sections = arguments.Advertisement().DataSections();
    for (uint32_t index = 0; index < sections.Size(); ++index) {
      BluetoothLEAdvertisementDataSection section = sections.GetAt(index);
      const uint8_t type = section.DataType();
      if (type != kServiceData16BitUuid && type != kServiceData128BitUuid) {
        continue;
      }

      DataReader reader = DataReader::FromBuffer(section.Data());
      std::vector<uint8_t> section_data(reader.UnconsumedBufferLength());
      reader.ReadBytes(winrt::array_view<uint8_t>(
          section_data.data(), section_data.data() + section_data.size()));

      const size_t prefix =
          type == kServiceData16BitUuid
              ? pxpPrefix(section_data, kPxpServiceUuid16LittleEndian)
              : pxpPrefix(section_data, kPxpServiceUuid128LittleEndian);
      if (prefix == 0) {
        continue;
      }

      Advertisement advertisement;
      advertisement.service_data.assign(section_data.begin() + prefix,
                                        section_data.end());
      advertisement.address = arguments.BluetoothAddress();
      advertisement.address_type =
          static_cast<uint8_t>(arguments.BluetoothAddressType());
      {
        std::lock_guard<std::mutex> lock(state.mutex);
        if (state.stop_requested) {
          return;
        }
        // A nearby device must not be able to stop the scan by flooding it:
        // drop the oldest candidate instead of failing.
        if (state.advertisements.size() >= kMaximumQueuedAdvertisements) {
          state.advertisements.pop_front();
        }
        state.advertisements.push_back(std::move(advertisement));
      }
      state.changed.notify_all();
      return;
    }
  } catch (winrt::hresult_error const &error) {
    setWorkerFailure(state, error.code());
  } catch (std::bad_alloc const &) {
    setWorkerFailure(state, E_OUTOFMEMORY);
  } catch (...) {
    setWorkerFailure(state, E_UNEXPECTED);
  }
}

void runWatcher(std::shared_ptr<ScannerState> state) noexcept {
  bool apartment_initialized = false;
  bool received_event_added = false;
  winrt::event_token received_token{};
  BluetoothLEAdvertisementWatcher watcher{nullptr};

  try {
    winrt::init_apartment(winrt::apartment_type::multi_threaded);
    apartment_initialized = true;

    watcher = BluetoothLEAdvertisementWatcher();
    watcher.AllowExtendedAdvertisements(true);
    watcher.ScanningMode(BluetoothLEScanningMode::Passive);
    received_token = watcher.Received(
        [state](BluetoothLEAdvertisementWatcher const &,
                BluetoothLEAdvertisementReceivedEventArgs const &arguments) {
          receiveAdvertisement(*state, arguments);
        });
    received_event_added = true;
    watcher.Start();

    {
      std::lock_guard<std::mutex> lock(state->mutex);
      state->startup_result = S_OK;
      state->startup_complete = true;
    }
    state->changed.notify_all();

    {
      std::unique_lock<std::mutex> lock(state->mutex);
      state->changed.wait(lock, [&state] {
        return state->stop_requested || state->worker_error != S_OK;
      });
    }
  } catch (winrt::hresult_error const &error) {
    setWorkerFailure(*state, error.code());
  } catch (std::bad_alloc const &) {
    setWorkerFailure(*state, E_OUTOFMEMORY);
  } catch (...) {
    setWorkerFailure(*state, E_UNEXPECTED);
  }

  try {
    if (watcher) {
      watcher.Stop();
    }
    if (received_event_added) {
      watcher.Received(received_token);
    }
  } catch (winrt::hresult_error const &error) {
    setWorkerFailure(*state, error.code());
  } catch (...) {
    setWorkerFailure(*state, E_UNEXPECTED);
  }

  // Release the WinRT object while the apartment is still initialized.
  watcher = nullptr;
  if (apartment_initialized) {
    winrt::uninit_apartment();
  }

  {
    std::lock_guard<std::mutex> lock(state->mutex);
    if (!state->startup_complete) {
      state->startup_result = E_FAIL;
      state->startup_complete = true;
    }
    state->worker_finished = true;
  }
  state->changed.notify_all();
}

}  // namespace

extern "C" int32_t hasskey_ble_scanner_create(
    HasskeyBLEScanner **scanner) noexcept {
  if (scanner == nullptr) {
    return E_POINTER;
  }
  *scanner = nullptr;

  try {
    auto created = std::make_unique<HasskeyBLEScanner>();
    created->state = std::make_shared<ScannerState>();
    created->worker = std::thread(runWatcher, created->state);
    *scanner = created.release();
    return S_OK;
  } catch (std::bad_alloc const &) {
    return E_OUTOFMEMORY;
  } catch (std::system_error const &) {
    return E_FAIL;
  } catch (...) {
    return E_UNEXPECTED;
  }
}

extern "C" int32_t hasskey_ble_scanner_next(
    HasskeyBLEScanner *scanner,
    uint32_t timeout_ms,
    uint8_t *service_data,
    uint32_t service_data_capacity,
    uint32_t *service_data_length,
    uint64_t *bluetooth_address,
    uint8_t *bluetooth_address_type) noexcept {
  try {
    if (scanner == nullptr || service_data == nullptr ||
        service_data_length == nullptr || bluetooth_address == nullptr ||
        bluetooth_address_type == nullptr) {
      return E_POINTER;
    }
    *service_data_length = 0;
    ScannerState &state = *scanner->state;

    std::unique_lock<std::mutex> lock(state.mutex);
    const bool ready = state.changed.wait_for(
        lock, std::chrono::milliseconds(timeout_ms), [&state] {
          return (state.startup_complete && FAILED(state.startup_result)) ||
                 !state.advertisements.empty() || state.worker_error != S_OK ||
                 state.worker_finished;
        });
    if (!ready) {
      return kScanTimedOut;
    }
    if (FAILED(state.startup_result)) {
      return state.startup_result;
    }
    if (state.worker_error != S_OK) {
      return state.worker_error;
    }
    if (state.advertisements.empty()) {
      return kScannerStopped;
    }
    Advertisement const &front = state.advertisements.front();
    if (front.service_data.size() > service_data_capacity) {
      return HRESULT_FROM_WIN32(ERROR_INSUFFICIENT_BUFFER);
    }
    if (!front.service_data.empty()) {
      std::memcpy(service_data, front.service_data.data(),
                  front.service_data.size());
    }
    *service_data_length = static_cast<uint32_t>(front.service_data.size());
    *bluetooth_address = front.address;
    *bluetooth_address_type = front.address_type;
    state.advertisements.pop_front();
    return kAdvertisementAvailable;
  } catch (std::system_error const &) {
    return E_FAIL;
  } catch (...) {
    return E_UNEXPECTED;
  }
}

extern "C" int32_t hasskey_ble_scanner_destroy(
    HasskeyBLEScanner *scanner) noexcept {
  if (scanner == nullptr) {
    return S_OK;
  }
  try {
    {
      std::lock_guard<std::mutex> lock(scanner->state->mutex);
      scanner->state->stop_requested = true;
    }
    scanner->state->changed.notify_all();
    if (scanner->worker.joinable()) {
      scanner->worker.join();
    }
  } catch (std::system_error const &) {
    return E_FAIL;
  } catch (...) {
    return E_UNEXPECTED;
  }
  // Callbacks still in flight keep the state alive through their own
  // reference; the handle itself can go now that the worker has stopped.
  delete scanner;
  return S_OK;
}
