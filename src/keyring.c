/* The one secret Hermit keeps in your login keyring: the key for its chats. */
#include <libsecret/secret.h>

static const SecretSchema schema = {
    "io.github.tdfb.Hermit", SECRET_SCHEMA_NONE,
    { { "purpose", SECRET_SCHEMA_ATTRIBUTE_STRING }, { NULL, 0 } }
};

/* Returns NULL on success, otherwise an error message for the caller to free.
 * *secret stays NULL if the keyring has no key for Hermit. */
char *hermit_keyring_lookup(char **secret)
{
    GError *error = NULL;
    *secret = secret_password_lookup_sync(&schema, NULL, &error,
                                          "purpose", "chat-key", NULL);
    if (!error)
        return NULL;
    char *message = g_strdup(error->message);
    g_error_free(error);
    return message;
}

char *hermit_keyring_store(const char *secret)
{
    GError *error = NULL;
    gboolean stored = secret_password_store_sync(
        &schema, SECRET_COLLECTION_DEFAULT, "Hermit chat encryption key",
        secret, NULL, &error, "purpose", "chat-key", NULL);
    if (stored && !error)
        return NULL;
    char *message = g_strdup(error ? error->message : "the keyring refused the key");
    g_clear_error(&error);
    return message;
}

void hermit_free_message(char *message)
{
    g_free(message);
}

void hermit_wipe_secret(char *secret)
{
    secret_password_free(secret);
}
