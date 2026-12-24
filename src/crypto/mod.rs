// Copyright (c) 2021 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! Crypto primitives used by the built-in auth plugins.
//!
//! The [`provider`] module defines the operations required by the plugins.
//! The built-in implementation lives in `builtin` and is available with the
//! `builtin_crypto` feature; callers can supply their own implementation
//! instead.

use crate::crypto::provider::CryptoProvider;

pub mod provider;

#[cfg(feature = "builtin_crypto")]
#[cfg_attr(docsrs, doc(cfg(feature = "builtin_crypto")))]
pub mod builtin;

#[cfg(feature = "builtin_crypto")]
#[cfg_attr(docsrs, doc(cfg(feature = "builtin_crypto")))]
pub use self::builtin::{Error, der, encrypt, rsa};

/// Verifies MariaDB shared secret generated for zero-config TLS validation.
///
/// The expected shared secret is computed as
/// `SHA256(password_hash || scramble || leaf_cert_fingerprint)`, encoded as an
/// uppercase hex string and compared with `server_shared_secret`.
///
/// Requires [`CryptoProvider::sha256`].
pub fn verify_mariadb_shared_secret(
    server_shared_secret: &[u8],
    password_hash: &[u8],
    scramble: &[u8],
    leaf_cert_fingerprint: &[u8],
    provider: &dyn provider::CryptoProvider,
) -> bool {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";

    let digest = provider.sha256(&[password_hash, scramble, leaf_cert_fingerprint]);
    let mut expected = [0_u8; 64];
    for (i, byte) in digest.iter().enumerate() {
        expected[2 * i] = HEX[(byte >> 4) as usize];
        expected[2 * i + 1] = HEX[(byte & 0x0F) as usize];
    }

    expected.as_slice() == server_shared_secret
}

/// The class to check if standard TLS validation failed, requiring a fallback
/// to MariaDB's "zero-config TLS" shared secret verification. It also holds the required piece of
/// info for that - the fingerprint of the server's leaf certificate.
pub struct MariaDbZeroConfigCheck {
    leaf_cert_fingerprint: Option<Vec<u8>>,
}

impl MariaDbZeroConfigCheck {
    /// Creates a new `MariaDbZeroConfigCheck` instance.
    pub fn new(leaf_cert_fingerprint: Option<Vec<u8>>) -> Self {
        Self {
            leaf_cert_fingerprint,
        }
    }

    /// Returns true if standard verification failed
    pub fn requires_zeroconfig_fallback(&self) -> bool {
        self.leaf_cert_fingerprint.is_some()
    }

    /// Returns the fingerprint of the server's leaf certificate
    pub fn leaf_cert_fingerprint(&self) -> &[u8] {
        self.leaf_cert_fingerprint
            .as_deref()
            .expect("leaf_cert_fingerprint must not be requested if standard validation passed")
    }
}

/// Returns the built-in provider if the `builtin_crypto` feature is enabled.
///
/// The auth plugins fall back to it when they were created without an explicit
/// provider.
pub fn builtin_crypto_provider() -> Option<&'static dyn CryptoProvider> {
    #[cfg(feature = "builtin_crypto")]
    {
        Some(&builtin::BuiltinCrypto)
    }
    #[cfg(not(feature = "builtin_crypto"))]
    {
        None
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::crypto::provider::{CryptoError, CryptoProvider};

    struct TestProvider;

    impl CryptoProvider for TestProvider {
        fn sha1(&self, _parts: &[&[u8]]) -> [u8; 20] {
            [0; 20]
        }
        fn sha256(&self, _parts: &[&[u8]]) -> [u8; 32] {
            [0xAB; 32]
        }
        fn rsa_encrypt(&self, _data: &[u8], _key: &[u8]) -> Result<Vec<u8>, CryptoError> {
            Err(CryptoError::Unsupported)
        }
    }

    #[test]
    fn verifies_mariadb_shared_secret_with_the_provider() {
        let provider = TestProvider;
        let expected = "AB".repeat(32);

        assert!(verify_mariadb_shared_secret(
            expected.as_bytes(),
            b"hash",
            b"scramble",
            b"fingerprint",
            &provider
        ));
        assert!(!verify_mariadb_shared_secret(
            b"00",
            b"hash",
            b"scramble",
            b"fingerprint",
            &provider
        ));
    }
}
