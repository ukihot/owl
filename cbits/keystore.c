#include <string.h>

/* Targets are ASCII UUID paths. Secrets are always exactly 32 bytes. */
#if defined(_WIN32)
#include <windows.h>
#include <wincred.h>

int owl_key_read(const char *name, unsigned char *out) {
    PCREDENTIALA credential;
    if (!CredReadA(name, CRED_TYPE_GENERIC, 0, &credential))
        return GetLastError() == ERROR_NOT_FOUND ? 0 : -1;
    int valid = credential->CredentialBlobSize == 32;
    if (valid) memcpy(out, credential->CredentialBlob, 32);
    SecureZeroMemory(credential->CredentialBlob, credential->CredentialBlobSize);
    CredFree(credential);
    return valid ? 1 : -1;
}

int owl_key_write(const char *name, unsigned char *key) {
    CREDENTIALA credential = {0};
    credential.Type = CRED_TYPE_GENERIC;
    credential.TargetName = (char *)name;
    credential.Persist = CRED_PERSIST_LOCAL_MACHINE;
    credential.CredentialBlobSize = 32;
    credential.CredentialBlob = key;
    return CredWriteA(&credential, 0) ? 1 : -1;
}

#elif defined(__APPLE__)
#include <Security/Security.h>

int owl_key_read(const char *name, unsigned char *out) {
    UInt32 len;
    void *data;
    OSStatus status = SecKeychainFindGenericPassword(NULL, 3, "owl", strlen(name), name, &len, &data, NULL);
    if (status == errSecItemNotFound) return 0;
    if (status != errSecSuccess) return -1;
    if (len == 32) memcpy(out, data, 32);
    SecKeychainItemFreeContent(NULL, data);
    return len == 32 ? 1 : -1;
}

int owl_key_write(const char *name, unsigned char *key) {
    OSStatus status = SecKeychainAddGenericPassword(NULL, 3, "owl", strlen(name), name, 32, key, NULL);
    if (status == errSecDuplicateItem) {
        SecKeychainItemRef item;
        status = SecKeychainFindGenericPassword(NULL, 3, "owl", strlen(name), name, NULL, NULL, &item);
        if (status == errSecSuccess) {
            status = SecKeychainItemModifyAttributesAndData(item, NULL, 32, key);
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

int owl_key_read(const char *name, unsigned char *out) {
    GError *error = NULL;
    SecretValue *value = secret_password_lookup_binary_sync(&schema, NULL, &error, "slot", name, NULL);
    if (error) { g_error_free(error); return -1; }
    if (!value) return 0;
    gsize len;
    const gchar *data = secret_value_get(value, &len);
    if (len == 32) memcpy(out, data, 32);
    secret_value_unref(value);
    return len == 32 ? 1 : -1;
}

int owl_key_write(const char *name, unsigned char *key) {
    GError *error = NULL;
    SecretValue *value = secret_value_new((const gchar *)key, 32, "application/octet-stream");
    gboolean ok = secret_password_store_binary_sync(&schema, SECRET_COLLECTION_DEFAULT, name,
                                                     value, NULL, &error, "slot", name, NULL);
    secret_value_unref(value);
    if (error) g_error_free(error);
    return ok ? 1 : -1;
}
#else
int owl_key_read(const char *name, unsigned char *out) { return -1; }
int owl_key_write(const char *name, unsigned char *key) { return -1; }
#endif
