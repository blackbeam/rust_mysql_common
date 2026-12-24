// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! Crypto provider used by the built-in auth plugins.
//!
//! The plugins use a [`CryptoProvider`] for their digest, KDF, signature and
//! RSA operations. The built-in implementation is available with the
//! `builtin_crypto` feature. Callers that can not link another digest or
//! cipher implementation may supply their own provider to the
//! `*_with_crypto_provider` constructors and keep the `builtin_crypto` feature
//! disabled.
//!
//! Operations that are not needed by every plugin have a default
//! implementation returning [`CryptoError::Unsupported`], so a provider only
//! has to implement the primitives it actually uses.

/// Crypto operations required by the built-in auth plugins.
pub trait CryptoProvider: Send + Sync {
    /// Returns the SHA-1 digest of the concatenation of `parts`.
    ///
    /// This is the same contract as in
    /// [`scramble_native`](crate::auth::plugins::mysql_native_password::scramble_native).
    fn sha1(&self, parts: &[&[u8]]) -> [u8; 20];

    /// Returns the SHA-256 digest of the concatenation of `parts`.
    ///
    /// This is the same contract as in
    /// [`scramble_sha256`](crate::auth::plugins::caching_sha2_password::scramble_sha256).
    fn sha256(&self, parts: &[&[u8]]) -> [u8; 32];

    /// Encrypts `data` with the RSA public key from `server_key_pem` using the
    /// padding expected by MySql (PKCS#1 OAEP).
    fn rsa_encrypt(&self, data: &[u8], server_key_pem: &[u8]) -> Result<Vec<u8>, CryptoError>;

    /// Fills `out` with the PBKDF2-HMAC-SHA512 derived key.
    fn pbkdf2_hmac_sha512(
        &self,
        password: &[u8],
        salt: &[u8],
        iterations: u32,
        out: &mut [u8],
    ) -> Result<(), CryptoError> {
        let _ = (password, salt, iterations, out);
        Err(CryptoError::Unsupported)
    }

    /// Returns the Ed25519 public key derived from a 32-byte secret seed.
    fn ed25519_public_key(&self, seed: &[u8; 32]) -> Result<[u8; 32], CryptoError> {
        let _ = seed;
        Err(CryptoError::Unsupported)
    }

    /// Signs `message` with the Ed25519 key derived from a 32-byte secret seed.
    fn ed25519_sign(&self, seed: &[u8; 32], message: &[u8]) -> Result<[u8; 64], CryptoError> {
        let _ = (seed, message);
        Err(CryptoError::Unsupported)
    }

    /// Fills `buf` with random bytes from the provider's RNG.
    fn fill_random(&self, buf: &mut [u8]) -> Result<(), CryptoError> {
        let _ = buf;
        Err(CryptoError::Unsupported)
    }
}

/// Error returned by the fallible [`CryptoProvider`] operations.
#[derive(Debug, thiserror::Error)]
pub enum CryptoError {
    /// The server public key can not be used.
    #[error("can not use the server public key")]
    BadKey,
    /// The provider does not support the requested operation.
    #[error("the crypto provider does not support this operation")]
    Unsupported,
    /// The feature required for the requested operation is not enabled.
    #[error("`{0}` feature must be enabled for this operation")]
    FeatureRequired(&'static str),
    /// Any other crypto error.
    #[error(transparent)]
    Other(Box<dyn std::error::Error + Send + Sync + 'static>),
}
