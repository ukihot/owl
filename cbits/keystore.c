#include <string.h>

/* Targets are ASCII UUID paths. Keys are exactly 32 bytes; storage credentials
 * (FR-STG-007) are variable length up to the caller's capacity.
 * owl_secret_read: 1 = found (*len set), 0 = not found, -1 = error or too large.
 * owl_secret_write: 1 = stored, -1 = error. */
#if defined(_WIN32)
#include <windows.h>
#include <wincred.h>

int owl_secret_read(const char *name, unsigned char *out, int capacity, int *len) {
    PCREDENTIALA credential;
    if (!CredReadA(name, CRED_TYPE_GENERIC, 0, &credential))
        return GetLastError() == ERROR_NOT_FOUND ? 0 : -1;
    int valid = credential->CredentialBlobSize <= (DWORD)capacity;
    if (valid) {
        memcpy(out, credential->CredentialBlob, credential->CredentialBlobSize);
        *len = (int)credential->CredentialBlobSize;
    }
    SecureZeroMemory(credential->CredentialBlob, credential->CredentialBlobSize);
    CredFree(credential);
    return valid ? 1 : -1;
}

int owl_secret_write(const char *name, unsigned char *data, int len) {
    CREDENTIALA credential = {0};
    credential.Type = CRED_TYPE_GENERIC;
    credential.TargetName = (char *)name;
    credential.Persist = CRED_PERSIST_LOCAL_MACHINE;
    credential.CredentialBlobSize = (DWORD)len;
    credential.CredentialBlob = data;
    return CredWriteA(&credential, 0) ? 1 : -1;
}

#elif defined(__APPLE__)
#include <Security/Security.h>

int owl_secret_read(const char *name, unsigned char *out, int capacity, int *len) {
    UInt32 found;
    void *data;
    OSStatus status = SecKeychainFindGenericPassword(NULL, 3, "owl", strlen(name), name, &found, &data, NULL);
    if (status == errSecItemNotFound) return 0;
    if (status != errSecSuccess) return -1;
    int valid = found <= (UInt32)capacity;
    if (valid) {
        memcpy(out, data, found);
        *len = (int)found;
    }
    SecKeychainItemFreeContent(NULL, data);
    return valid ? 1 : -1;
}

int owl_secret_write(const char *name, unsigned char *data, int len) {
    OSStatus status = SecKeychainAddGenericPassword(NULL, 3, "owl", strlen(name), name, (UInt32)len, data, NULL);
    if (status == errSecDuplicateItem) {
        SecKeychainItemRef item;
        status = SecKeychainFindGenericPassword(NULL, 3, "owl", strlen(name), name, NULL, NULL, &item);
        if (status == errSecSuccess) {
            status = SecKeychainItemModifyAttributesAndData(item, NULL, (UInt32)len, data);
            CFRelease(item);
        }
    }
    return status == errSecSuccess ? 1 : -1;
}

#elif defined(__linux__)
#include <libsecret/secret.h>

static const SecretSchema schema = {
    "org.owl.Key", SECRET_SCHEMA_NONE, {{"slot", SECRET_SCHEMA_ATTRIBUTE_STRING}, {NULL, 0}}
};

int owl_secret_read(const char *name, unsigned char *out, int capacity, int *len) {
    GError *error = NULL;
    SecretValue *value = secret_password_lookup_binary_sync(&schema, NULL, &error, "slot", name, NULL);
    if (error) { g_error_free(error); return -1; }
    if (!value) return 0;
    gsize found;
    const gchar *data = secret_value_get(value, &found);
    int valid = found <= (gsize)capacity;
    if (valid) {
        memcpy(out, data, found);
        *len = (int)found;
    }
    secret_value_unref(value);
    return valid ? 1 : -1;
}

int owl_secret_write(const char *name, unsigned char *data, int len) {
    GError *error = NULL;
    SecretValue *value = secret_value_new((const gchar *)data, (gsize)len, "application/octet-stream");
    gboolean ok = secret_password_store_binary_sync(&schema, SECRET_COLLECTION_DEFAULT, name,
                                                     value, NULL, &error, "slot", name, NULL);
    secret_value_unref(value);
    if (error) g_error_free(error);
    return ok ? 1 : -1;
}
#else
int owl_secret_read(const char *name, unsigned char *out, int capacity, int *len) {
    (void)name; (void)out; (void)capacity; (void)len;
    return -1;
}
int owl_secret_write(const char *name, unsigned char *data, int len) {
    (void)name; (void)data; (void)len;
    return -1;
}
#endif

int owl_key_read(const char *name, unsigned char *out) {
    int len = 0;
    int status = owl_secret_read(name, out, 32, &len);
    return status == 1 && len == 32 ? 1 : status == 0 ? 0 : -1;
}

int owl_key_write(const char *name, unsigned char *key) {
    return owl_secret_write(name, key, 32);
}
