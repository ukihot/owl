#ifndef HASSKEY_LINUX_BLE_H
#define HASSKEY_LINUX_BLE_H

#include <stdint.h>

typedef struct HasskeyBLEScanner HasskeyBLEScanner;

/* Error codes are negative so they cannot collide with the positive
 * result codes of hasskey_ble_scanner_next. */
#define HASSKEY_BLE_UNAVAILABLE (-1001) /* no BlueZ / no powered adapter */
#define HASSKEY_BLE_DBUS_ERROR (-1002)
#define HASSKEY_BLE_NO_MEMORY (-1003)
#define HASSKEY_BLE_INVALID_ARGUMENT (-1004)

/* Starts a passive LE scan for PXP service data through BlueZ (D-Bus).
 * Blocks until discovery has started or failed. */
int32_t hasskey_ble_scanner_create(HasskeyBLEScanner **scanner);

/* Copies the next service data (after the UUID) into the caller's buffer.
 * No memory crosses the boundary. Returns 1 when an advertisement was
 * copied, 2 on timeout, 3 if the scanner stopped, otherwise a negative
 * error code above. The address type is 0 = public, 1 = random,
 * 2 = unspecified, matching the Windows bridge. */
int32_t hasskey_ble_scanner_next(
    HasskeyBLEScanner *scanner,
    uint32_t timeout_ms,
    uint8_t *service_data,
    uint32_t service_data_capacity,
    uint32_t *service_data_length,
    uint64_t *bluetooth_address,
    uint8_t *bluetooth_address_type);

/* Stops discovery, waits for the worker thread and frees the scanner. */
int32_t hasskey_ble_scanner_destroy(HasskeyBLEScanner *scanner);

#endif
