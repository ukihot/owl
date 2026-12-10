#ifndef HASSKEY_WINDOWS_BLE_H
#define HASSKEY_WINDOWS_BLE_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#define HASSKEY_NOEXCEPT noexcept
#else
#define HASSKEY_NOEXCEPT
#endif

typedef struct HasskeyBLEScanner HasskeyBLEScanner;

/* Starts a passive scan for PXP service data. */
int32_t hasskey_ble_scanner_create(HasskeyBLEScanner **scanner) HASSKEY_NOEXCEPT;

/* Copies the next service data (after the 16-byte UUID) into the caller's
 * buffer. No memory crosses the boundary. Returns 1 when an advertisement was
 * copied, 2 on timeout, 3 if the scanner stopped, otherwise an HRESULT. */
int32_t hasskey_ble_scanner_next(
    HasskeyBLEScanner *scanner,
    uint32_t timeout_ms,
    uint8_t *service_data,
    uint32_t service_data_capacity,
    uint32_t *service_data_length,
    uint64_t *bluetooth_address,
    uint8_t *bluetooth_address_type) HASSKEY_NOEXCEPT;

/* Stops the scan, waits for the worker thread and frees the scanner. On
 * failure the scanner is leaked rather than freed while still in use. */
int32_t hasskey_ble_scanner_destroy(HasskeyBLEScanner *scanner) HASSKEY_NOEXCEPT;

#ifdef __cplusplus
}
#endif

#undef HASSKEY_NOEXCEPT

#endif
