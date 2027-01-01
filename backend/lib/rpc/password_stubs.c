#include <string.h>
#include <sodium.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/threads.h>

/* Copy both inputs before releasing the runtime lock. The empty verifier
   requests a fresh salt and hash. */
CAMLprim value prigh_password(value password, value verifier)
{
    CAMLparam2(password, verifier);
    char encoded[crypto_pwhash_STRBYTES];
    char bytes[1024];
    size_t len = caml_string_length(password);
    size_t n = caml_string_length(verifier);
    if (len > sizeof bytes || n >= sizeof encoded || sodium_init() < 0)
        caml_failwith("Password hashing unavailable");
    memcpy(encoded, String_val(verifier), n);
    encoded[n] = '\0';
    memcpy(bytes, String_val(password), len);
    caml_enter_blocking_section();
    int result = n
        ? crypto_pwhash_str_verify(encoded, bytes, len)
        : crypto_pwhash_str_alg(encoded, bytes, len,
                                crypto_pwhash_OPSLIMIT_INTERACTIVE,
                                crypto_pwhash_MEMLIMIT_INTERACTIVE,
                                crypto_pwhash_ALG_ARGON2ID13);
    sodium_memzero(bytes, sizeof bytes);
    caml_leave_blocking_section();
    if (!n && result != 0)
        caml_failwith("Password hashing unavailable");
    CAMLreturn(caml_copy_string(result == 0 ? encoded : ""));
}
