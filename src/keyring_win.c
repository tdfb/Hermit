/* The same interface as keyring.c, for Windows: the key for Hermit's chats is
 * kept in Credential Manager, under your Windows account. */
#include <windows.h>
#include <wincred.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define TARGET L"io.github.tdfb.Hermit/chat-key"

static char *failure(DWORD code)
{
    char *message = malloc(64);
    if (message)
        snprintf(message, 64, "Credential Manager error %lu", (unsigned long)code);
    return message;
}

/* Returns NULL on success, otherwise an error message for the caller to free.
 * *secret stays NULL if there is no key for Hermit. */
char *hermit_keyring_lookup(char **secret)
{
    PCREDENTIALW found = NULL;
    *secret = NULL;
    if (!CredReadW(TARGET, CRED_TYPE_GENERIC, 0, &found)) {
        DWORD code = GetLastError();
        return code == ERROR_NOT_FOUND ? NULL : failure(code);
    }
    *secret = calloc(found->CredentialBlobSize + 1, 1);
    if (*secret)
        memcpy(*secret, found->CredentialBlob, found->CredentialBlobSize);
    SecureZeroMemory(found->CredentialBlob, found->CredentialBlobSize);
    CredFree(found);
    return *secret ? NULL : failure(ERROR_OUTOFMEMORY);
}

char *hermit_keyring_store(const char *secret)
{
    CREDENTIALW entry = {0};
    entry.Type = CRED_TYPE_GENERIC;
    entry.TargetName = TARGET;
    entry.Comment = L"Hermit chat encryption key";
    entry.UserName = L"Hermit";
    entry.CredentialBlobSize = (DWORD)strlen(secret);
    entry.CredentialBlob = (LPBYTE)secret;
    entry.Persist = CRED_PERSIST_LOCAL_MACHINE; /* stays on this computer */
    return CredWriteW(&entry, 0) ? NULL : failure(GetLastError());
}

void hermit_free_message(char *message)
{
    free(message);
}

void hermit_wipe_secret(char *secret)
{
    SecureZeroMemory(secret, strlen(secret));
    free(secret);
}
