// OS access only: receive BLE advertisements through BlueZ's D-Bus API and
// hand the raw PXP service data to Haskell. No PXP processing happens here.
//
// BlueZ is used instead of a raw HCI socket: no extra privileges are needed
// and the scan coexists with the system Bluetooth daemon, which refcounts
// discovery per D-Bus client.
#include "linux_ble.h"

#include <gio/gio.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define BLUEZ_NAME "org.bluez"
#define ADAPTER_INTERFACE "org.bluez.Adapter1"
#define DEVICE_INTERFACE "org.bluez.Device1"
#define PXP_SERVICE_UUID "0000fff9-0000-1000-8000-00805f9b34fb"

#define RESULT_AVAILABLE 1
#define RESULT_TIMEOUT 2
#define RESULT_STOPPED 3
#define MAX_QUEUED 64
// One AD structure carries at most 254 bytes after its type byte, so the
// service data after the shortest (2-byte) UUID is at most 252 bytes.
#define MAX_SERVICE_DATA 252
// Bound the device cache: a busy radio environment (or a hostile one
// rotating random addresses) must not grow it without limit during a scan.
#define MAX_CACHED_DEVICES 256

typedef struct {
  uint8_t service_data[MAX_SERVICE_DATA];
  uint32_t service_data_length;
  uint64_t address;
  uint8_t address_type;
} Advertisement;

typedef struct {
  uint64_t address;
  uint8_t address_type;
  int known;
} DeviceInfo;

struct HasskeyBLEScanner {
  pthread_t worker;
  pthread_mutex_t mutex;
  pthread_cond_t changed;
  Advertisement queue[MAX_QUEUED];
  size_t queue_head;
  size_t queue_count;
  int startup_complete;
  int32_t startup_result;
  int32_t worker_error;
  int stop_requested;
  int worker_finished;

  // Owned by the worker thread.
  GMainContext *context;
  GMainLoop *loop;
  GDBusConnection *connection;
  gchar *adapter_path;
  int discovery_started;
  GHashTable *devices; // object path -> DeviceInfo*
};

static void set_worker_failure(HasskeyBLEScanner *scanner, int32_t result) {
  pthread_mutex_lock(&scanner->mutex);
  if (!scanner->startup_complete) {
    scanner->startup_result = result;
    scanner->startup_complete = 1;
  } else if (scanner->worker_error == 0) {
    scanner->worker_error = result;
  }
  pthread_cond_broadcast(&scanner->changed);
  pthread_mutex_unlock(&scanner->mutex);
}

static void enqueue(HasskeyBLEScanner *scanner, const uint8_t *data,
                    size_t length, uint64_t address, uint8_t address_type) {
  // Empty service data carries no advertisement; g_variant_get_fixed_array
  // may also hand back NULL for it, and memcpy(NULL, ..., 0) is UB.
  if (data == NULL || length == 0 || length > MAX_SERVICE_DATA) {
    return;
  }
  pthread_mutex_lock(&scanner->mutex);
  if (!scanner->stop_requested) {
    if (scanner->queue_count == MAX_QUEUED) {
      // A nearby device must not be able to stop the scan by flooding it:
      // drop the oldest candidate instead of failing.
      scanner->queue_head = (scanner->queue_head + 1) % MAX_QUEUED;
      scanner->queue_count--;
    }
    size_t tail = (scanner->queue_head + scanner->queue_count) % MAX_QUEUED;
    memcpy(scanner->queue[tail].service_data, data, length);
    scanner->queue[tail].service_data_length = (uint32_t)length;
    scanner->queue[tail].address = address;
    scanner->queue[tail].address_type = address_type;
    scanner->queue_count++;
  }
  pthread_cond_broadcast(&scanner->changed);
  pthread_mutex_unlock(&scanner->mutex);
}

// "AA:BB:CC:DD:EE:FF" -> 0xAABBCCDDEEFF, matching the Windows bridge's
// BluetoothAddress. Strictly two hex digits per octet, colon-separated,
// nothing else: no whitespace, sign, 0x prefix or single-digit octets
// (strtol would have accepted all of those). Returns 0 on a malformed
// address.
static int hex_digit(char c) {
  if (c >= '0' && c <= '9') {
    return c - '0';
  }
  if (c >= 'a' && c <= 'f') {
    return c - 'a' + 10;
  }
  if (c >= 'A' && c <= 'F') {
    return c - 'A' + 10;
  }
  return -1;
}

static uint64_t parse_address(const char *text) {
  if (text == NULL || strlen(text) != 17) {
    return 0;
  }
  uint64_t address = 0;
  for (int part = 0; part < 6; part++) {
    const char *octet = text + part * 3;
    int high = hex_digit(octet[0]);
    int low = hex_digit(octet[1]);
    if (high < 0 || low < 0) {
      return 0;
    }
    if (part < 5 && octet[2] != ':') {
      return 0;
    }
    address = (address << 8) | (uint64_t)(high * 16 + low);
  }
  return address;
}

static uint8_t parse_address_type(const char *text) {
  if (text != NULL && strcmp(text, "public") == 0) {
    return 0;
  }
  if (text != NULL && strcmp(text, "random") == 0) {
    return 1;
  }
  return 2;
}

// Update the cached address/type for a device from a property dictionary
// and enqueue any PXP service data it carries. Worker thread only.
static void process_device_properties(HasskeyBLEScanner *scanner,
                                      const char *path, GVariant *props) {
  DeviceInfo *info = g_hash_table_lookup(scanner->devices, path);
  if (info == NULL) {
    if (g_hash_table_size(scanner->devices) >= MAX_CACHED_DEVICES) {
      // Evict an arbitrary cached device to stay within the cap. Losing
      // one only means its address is fetched again if it reappears.
      GHashTableIter evict_iter;
      gpointer evict_key = NULL;
      g_hash_table_iter_init(&evict_iter, scanner->devices);
      if (g_hash_table_iter_next(&evict_iter, &evict_key, NULL)) {
        g_hash_table_remove(scanner->devices, evict_key);
      }
    }
    info = g_new0(DeviceInfo, 1);
    g_hash_table_insert(scanner->devices, g_strdup(path), info);
  }
  const char *address_text = NULL;
  if (g_variant_lookup(props, "Address", "&s", &address_text)) {
    uint64_t address = parse_address(address_text);
    if (address != 0) {
      info->address = address;
      info->known = 1;
    }
  }
  const char *type_text = NULL;
  if (g_variant_lookup(props, "AddressType", "&s", &type_text)) {
    info->address_type = parse_address_type(type_text);
  }

  GVariant *service_data = g_variant_lookup_value(
      props, "ServiceData", G_VARIANT_TYPE("a{sv}"));
  if (service_data == NULL) {
    return;
  }
  GVariantIter iter;
  g_variant_iter_init(&iter, service_data);
  const char *uuid = NULL;
  GVariant *value = NULL;
  while (g_variant_iter_next(&iter, "{&sv}", &uuid, &value)) {
    if (g_ascii_strcasecmp(uuid, PXP_SERVICE_UUID) == 0 &&
        g_variant_is_of_type(value, G_VARIANT_TYPE("ay"))) {
      gsize length = 0;
      const uint8_t *bytes =
          g_variant_get_fixed_array(value, &length, sizeof(uint8_t));
      enqueue(scanner, bytes, length, info->address, info->address_type);
    }
    g_variant_unref(value);
  }
  g_variant_unref(service_data);
}

// PropertiesChanged may carry ServiceData for a device we have not seen
// (no Address yet). Fetch the full property set once. Worker thread only.
static void fetch_device_properties(HasskeyBLEScanner *scanner,
                                    const char *path) {
  GError *error = NULL;
  GVariant *reply = g_dbus_connection_call_sync(
      scanner->connection, BLUEZ_NAME, path,
      "org.freedesktop.DBus.Properties", "GetAll",
      g_variant_new("(s)", DEVICE_INTERFACE), G_VARIANT_TYPE("(a{sv})"),
      G_DBUS_CALL_FLAGS_NONE, 5000, NULL, &error);
  if (reply == NULL) {
    g_clear_error(&error);
    return;
  }
  GVariant *props = NULL;
  g_variant_get(reply, "(@a{sv})", &props);
  process_device_properties(scanner, path, props);
  g_variant_unref(props);
  g_variant_unref(reply);
}

static void on_properties_changed(GDBusConnection *connection,
                                  const gchar *sender_name,
                                  const gchar *object_path,
                                  const gchar *interface_name,
                                  const gchar *signal_name,
                                  GVariant *parameters, gpointer user_data) {
  (void)connection;
  (void)sender_name;
  (void)interface_name;
  (void)signal_name;
  HasskeyBLEScanner *scanner = user_data;
  const char *changed_interface = NULL;
  GVariant *changed = NULL;
  g_variant_get(parameters, "(&s@a{sv}@as)", &changed_interface, &changed,
                NULL);
  if (strcmp(changed_interface, DEVICE_INTERFACE) == 0) {
    DeviceInfo *info = g_hash_table_lookup(scanner->devices, object_path);
    GVariant *service_data = g_variant_lookup_value(
        changed, "ServiceData", G_VARIANT_TYPE("a{sv}"));
    int has_service_data = service_data != NULL;
    if (service_data != NULL) {
      g_variant_unref(service_data);
    }
    if (has_service_data && (info == NULL || !info->known)) {
      fetch_device_properties(scanner, object_path);
    } else {
      process_device_properties(scanner, object_path, changed);
    }
  }
  g_variant_unref(changed);
}

static void on_interfaces_added(GDBusConnection *connection,
                                const gchar *sender_name,
                                const gchar *object_path,
                                const gchar *interface_name,
                                const gchar *signal_name,
                                GVariant *parameters, gpointer user_data) {
  (void)connection;
  (void)sender_name;
  (void)object_path;
  (void)interface_name;
  (void)signal_name;
  HasskeyBLEScanner *scanner = user_data;
  const char *path = NULL;
  GVariant *interfaces = NULL;
  g_variant_get(parameters, "(&o@a{sa{sv}})", &path, &interfaces);
  GVariant *props = g_variant_lookup_value(interfaces, DEVICE_INTERFACE,
                                           G_VARIANT_TYPE("a{sv}"));
  if (props != NULL) {
    process_device_properties(scanner, path, props);
    g_variant_unref(props);
  }
  g_variant_unref(interfaces);
}

// A device BlueZ no longer knows about leaves the cache, so a long scan
// in a busy environment does not accumulate stale entries.
static void on_interfaces_removed(GDBusConnection *connection,
                                  const gchar *sender_name,
                                  const gchar *object_path,
                                  const gchar *interface_name,
                                  const gchar *signal_name,
                                  GVariant *parameters, gpointer user_data) {
  (void)connection;
  (void)sender_name;
  (void)object_path;
  (void)interface_name;
  (void)signal_name;
  HasskeyBLEScanner *scanner = user_data;
  const char *path = NULL;
  GVariant *interfaces = NULL;
  g_variant_get(parameters, "(&o@as)", &path, &interfaces);
  GVariantIter iter;
  g_variant_iter_init(&iter, interfaces);
  const char *removed = NULL;
  while (g_variant_iter_next(&iter, "&s", &removed)) {
    if (strcmp(removed, DEVICE_INTERFACE) == 0) {
      g_hash_table_remove(scanner->devices, path);
      break;
    }
  }
  g_variant_unref(interfaces);
}

// Find the first powered adapter and seed the device cache from the
// managed objects. Returns 0, or a negative error code.
static int32_t find_adapter(HasskeyBLEScanner *scanner) {
  GError *error = NULL;
  GVariant *reply = g_dbus_connection_call_sync(
      scanner->connection, BLUEZ_NAME, "/",
      "org.freedesktop.DBus.ObjectManager", "GetManagedObjects", NULL,
      G_VARIANT_TYPE("(a{oa{sa{sv}}})"), G_DBUS_CALL_FLAGS_NONE, 5000, NULL,
      &error);
  if (reply == NULL) {
    int32_t result = HASSKEY_BLE_DBUS_ERROR;
    if (g_error_matches(error, G_DBUS_ERROR, G_DBUS_ERROR_SERVICE_UNKNOWN) ||
        g_error_matches(error, G_DBUS_ERROR, G_DBUS_ERROR_NAME_HAS_NO_OWNER)) {
      result = HASSKEY_BLE_UNAVAILABLE;
    }
    g_clear_error(&error);
    return result;
  }

  GVariant *objects = NULL;
  g_variant_get(reply, "(@a{oa{sa{sv}}})", &objects);
  GVariantIter object_iter;
  g_variant_iter_init(&object_iter, objects);
  const char *path = NULL;
  GVariant *interfaces = NULL;
  while (g_variant_iter_next(&object_iter, "{&o@a{sa{sv}}}", &path,
                             &interfaces)) {
    GVariant *adapter = g_variant_lookup_value(interfaces, ADAPTER_INTERFACE,
                                               G_VARIANT_TYPE("a{sv}"));
    if (adapter != NULL) {
      gboolean powered = FALSE;
      g_variant_lookup(adapter, "Powered", "b", &powered);
      if (powered && scanner->adapter_path == NULL) {
        scanner->adapter_path = g_strdup(path);
      }
      g_variant_unref(adapter);
    }
    GVariant *device = g_variant_lookup_value(interfaces, DEVICE_INTERFACE,
                                              G_VARIANT_TYPE("a{sv}"));
    if (device != NULL) {
      process_device_properties(scanner, path, device);
      g_variant_unref(device);
    }
    g_variant_unref(interfaces);
  }
  g_variant_unref(objects);
  g_variant_unref(reply);
  return scanner->adapter_path != NULL ? 0 : HASSKEY_BLE_UNAVAILABLE;
}

static int32_t call_adapter(HasskeyBLEScanner *scanner, const char *method,
                            GVariant *parameters) {
  GError *error = NULL;
  GVariant *reply = g_dbus_connection_call_sync(
      scanner->connection, BLUEZ_NAME, scanner->adapter_path,
      ADAPTER_INTERFACE, method, parameters, NULL, G_DBUS_CALL_FLAGS_NONE,
      5000, NULL, &error);
  if (reply == NULL) {
    g_clear_error(&error);
    return HASSKEY_BLE_DBUS_ERROR;
  }
  g_variant_unref(reply);
  return 0;
}

static int32_t start_discovery(HasskeyBLEScanner *scanner) {
  // DuplicateData: report every advertisement, not only changes; the phone
  // repeats the same service data while it waits.
  GVariantBuilder filter;
  g_variant_builder_init(&filter, G_VARIANT_TYPE("a{sv}"));
  g_variant_builder_add(&filter, "{sv}", "Transport",
                        g_variant_new_string("le"));
  g_variant_builder_add(&filter, "{sv}", "DuplicateData",
                        g_variant_new_boolean(TRUE));
  int32_t result = call_adapter(scanner, "SetDiscoveryFilter",
                                g_variant_new("(a{sv})", &filter));
  if (result != 0) {
    return result;
  }
  result = call_adapter(scanner, "StartDiscovery", NULL);
  if (result == 0) {
    scanner->discovery_started = 1;
  }
  return result;
}

static gboolean stop_and_quit(gpointer user_data) {
  HasskeyBLEScanner *scanner = user_data;
  if (scanner->discovery_started) {
    call_adapter(scanner, "StopDiscovery", NULL);
    scanner->discovery_started = 0;
  }
  g_main_loop_quit(scanner->loop);
  return G_SOURCE_REMOVE;
}

static void *run_scanner(void *user_data) {
  HasskeyBLEScanner *scanner = user_data;
  scanner->context = g_main_context_new();
  g_main_context_push_thread_default(scanner->context);
  scanner->loop = g_main_loop_new(scanner->context, FALSE);
  scanner->devices = g_hash_table_new_full(g_str_hash, g_str_equal, g_free,
                                           g_free);

  GError *error = NULL;
  scanner->connection = g_bus_get_sync(G_BUS_TYPE_SYSTEM, NULL, &error);
  if (scanner->connection == NULL) {
    g_clear_error(&error);
    set_worker_failure(scanner, HASSKEY_BLE_UNAVAILABLE);
    goto finish;
  }

  // Subscribe before starting discovery so no advertisement is missed
  // between StartDiscovery and the subscription.
  g_dbus_connection_signal_subscribe(
      scanner->connection, BLUEZ_NAME, "org.freedesktop.DBus.Properties",
      "PropertiesChanged", NULL, DEVICE_INTERFACE,
      G_DBUS_SIGNAL_FLAGS_NONE, on_properties_changed, scanner, NULL);
  g_dbus_connection_signal_subscribe(
      scanner->connection, BLUEZ_NAME, "org.freedesktop.DBus.ObjectManager",
      "InterfacesAdded", "/", NULL, G_DBUS_SIGNAL_FLAGS_NONE,
      on_interfaces_added, scanner, NULL);
  g_dbus_connection_signal_subscribe(
      scanner->connection, BLUEZ_NAME, "org.freedesktop.DBus.ObjectManager",
      "InterfacesRemoved", "/", NULL, G_DBUS_SIGNAL_FLAGS_NONE,
      on_interfaces_removed, scanner, NULL);

  int32_t result = find_adapter(scanner);
  if (result == 0) {
    result = start_discovery(scanner);
  }
  if (result != 0) {
    set_worker_failure(scanner, result);
    goto finish;
  }

  pthread_mutex_lock(&scanner->mutex);
  scanner->startup_result = 0;
  scanner->startup_complete = 1;
  int stop = scanner->stop_requested;
  pthread_cond_broadcast(&scanner->changed);
  pthread_mutex_unlock(&scanner->mutex);
  if (!stop) {
    g_main_loop_run(scanner->loop);
  }

finish:
  if (scanner->discovery_started) {
    call_adapter(scanner, "StopDiscovery", NULL);
    scanner->discovery_started = 0;
  }
  if (scanner->connection != NULL) {
    g_object_unref(scanner->connection);
    scanner->connection = NULL;
  }
  g_hash_table_unref(scanner->devices);
  scanner->devices = NULL;
  g_free(scanner->adapter_path);
  scanner->adapter_path = NULL;
  // loop/context are freed by destroy after the join: destroy may still
  // invoke into the context while the worker is finishing.
  g_main_context_pop_thread_default(scanner->context);

  pthread_mutex_lock(&scanner->mutex);
  if (!scanner->startup_complete) {
    scanner->startup_result = HASSKEY_BLE_DBUS_ERROR;
    scanner->startup_complete = 1;
  }
  scanner->worker_finished = 1;
  pthread_cond_broadcast(&scanner->changed);
  pthread_mutex_unlock(&scanner->mutex);
  return NULL;
}

int32_t hasskey_ble_scanner_create(HasskeyBLEScanner **scanner_out) {
  if (scanner_out == NULL) {
    return HASSKEY_BLE_INVALID_ARGUMENT;
  }
  *scanner_out = NULL;
  HasskeyBLEScanner *scanner = calloc(1, sizeof(HasskeyBLEScanner));
  if (scanner == NULL) {
    return HASSKEY_BLE_NO_MEMORY;
  }
  pthread_mutex_init(&scanner->mutex, NULL);
  pthread_condattr_t cond_attr;
  pthread_condattr_init(&cond_attr);
  pthread_condattr_setclock(&cond_attr, CLOCK_MONOTONIC);
  pthread_cond_init(&scanner->changed, &cond_attr);
  pthread_condattr_destroy(&cond_attr);
  if (pthread_create(&scanner->worker, NULL, run_scanner, scanner) != 0) {
    pthread_cond_destroy(&scanner->changed);
    pthread_mutex_destroy(&scanner->mutex);
    free(scanner);
    return HASSKEY_BLE_NO_MEMORY;
  }

  // Wait for startup so "no adapter" is reported by create, not by the
  // first next call.
  pthread_mutex_lock(&scanner->mutex);
  while (!scanner->startup_complete) {
    pthread_cond_wait(&scanner->changed, &scanner->mutex);
  }
  int32_t result = scanner->startup_result;
  pthread_mutex_unlock(&scanner->mutex);
  if (result != 0) {
    hasskey_ble_scanner_destroy(scanner);
    return result;
  }
  *scanner_out = scanner;
  return 0;
}

int32_t hasskey_ble_scanner_next(HasskeyBLEScanner *scanner,
                                 uint32_t timeout_ms, uint8_t *service_data,
                                 uint32_t service_data_capacity,
                                 uint32_t *service_data_length,
                                 uint64_t *bluetooth_address,
                                 uint8_t *bluetooth_address_type) {
  if (scanner == NULL || service_data == NULL ||
      service_data_length == NULL || bluetooth_address == NULL ||
      bluetooth_address_type == NULL) {
    return HASSKEY_BLE_INVALID_ARGUMENT;
  }
  *service_data_length = 0;

  struct timespec deadline;
  clock_gettime(CLOCK_MONOTONIC, &deadline);
  deadline.tv_sec += timeout_ms / 1000;
  deadline.tv_nsec += (long)(timeout_ms % 1000) * 1000000L;
  if (deadline.tv_nsec >= 1000000000L) {
    deadline.tv_sec++;
    deadline.tv_nsec -= 1000000000L;
  }

  pthread_mutex_lock(&scanner->mutex);
  int32_t result;
  for (;;) {
    if (scanner->queue_count > 0) {
      Advertisement *front = &scanner->queue[scanner->queue_head];
      if (front->service_data_length > service_data_capacity) {
        result = HASSKEY_BLE_INVALID_ARGUMENT;
        break;
      }
      memcpy(service_data, front->service_data, front->service_data_length);
      *service_data_length = front->service_data_length;
      *bluetooth_address = front->address;
      *bluetooth_address_type = front->address_type;
      scanner->queue_head = (scanner->queue_head + 1) % MAX_QUEUED;
      scanner->queue_count--;
      result = RESULT_AVAILABLE;
      break;
    }
    if (scanner->worker_error != 0) {
      result = scanner->worker_error;
      break;
    }
    if (scanner->worker_finished) {
      result = RESULT_STOPPED;
      break;
    }
    if (pthread_cond_timedwait(&scanner->changed, &scanner->mutex,
                               &deadline) != 0 &&
        scanner->queue_count == 0 && scanner->worker_error == 0 &&
        !scanner->worker_finished) {
      result = RESULT_TIMEOUT;
      break;
    }
  }
  pthread_mutex_unlock(&scanner->mutex);
  return result;
}

int32_t hasskey_ble_scanner_destroy(HasskeyBLEScanner *scanner) {
  if (scanner == NULL) {
    return 0;
  }
  pthread_mutex_lock(&scanner->mutex);
  scanner->stop_requested = 1;
  int finished = scanner->worker_finished;
  pthread_cond_broadcast(&scanner->changed);
  pthread_mutex_unlock(&scanner->mutex);

  if (!finished && scanner->context != NULL && scanner->loop != NULL) {
    g_main_context_invoke(scanner->context, stop_and_quit, scanner);
  }
  pthread_join(scanner->worker, NULL);
  if (scanner->loop != NULL) {
    g_main_loop_unref(scanner->loop);
  }
  if (scanner->context != NULL) {
    g_main_context_unref(scanner->context);
  }
  pthread_cond_destroy(&scanner->changed);
  pthread_mutex_destroy(&scanner->mutex);
  free(scanner);
  return 0;
}
