// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! The built-in crypto provider and the digest and RSA code it is based on.

use self::rsa::{PaddingError, PubkeyError};

use crate::crypto::provider::{CryptoError, CryptoProvider};

pub mod der;
pub mod rsa;

#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error(transparent)]
    Key(#[from] PubkeyError),
    #[error(transparent)]
    Padding(#[from] PaddingError),
}

/// Helper function to encrypt mysql password using a public key loaded from a server.
///
/// It will use OAEP padding, so MySql versions prior to 8.0.5 are not supported.
pub fn encrypt(pass: &[u8], key: &[u8]) -> Result<Vec<u8>, Error> {
    let pub_key = self::rsa::PublicKey::from_pem(key)?;
    let pad = self::rsa::Pkcs1OaepPadding::new(self::rsa::GetRandom);
    Ok(pub_key.encrypt_block(pass, pad)?)
}

/// The provider backed by the `sha1`, `sha2` and RSA implementations of this
/// crate.
#[cfg_attr(docsrs, doc(cfg(feature = "builtin_crypto")))]
#[derive(Debug, Default, Clone, Copy)]
pub struct BuiltinCrypto;

impl CryptoProvider for BuiltinCrypto {
    fn sha1(&self, parts: &[&[u8]]) -> [u8; 20] {
        use sha1::{Digest, Sha1};

        let mut hasher = Sha1::new();
        for part in parts {
            hasher.update(part);
        }
        hasher.finalize().into()
    }

    fn sha256(&self, parts: &[&[u8]]) -> [u8; 32] {
        use sha2::{Digest, Sha256};

        let mut hasher = Sha256::default();
        for part in parts {
            hasher.update(part);
        }

        let mut out = [0; 32];
        out.copy_from_slice(&hasher.finalize());
        out
    }

    fn rsa_encrypt(&self, data: &[u8], server_key_pem: &[u8]) -> Result<Vec<u8>, CryptoError> {
        encrypt(data, server_key_pem).map_err(|err| match err {
            Error::Key(_) => CryptoError::BadKey,
            Error::Padding(e) => CryptoError::Other(Box::new(e)),
        })
    }

    fn pbkdf2_hmac_sha512(
        &self,
        password: &[u8],
        salt: &[u8],
        iterations: u32,
        out: &mut [u8],
    ) -> Result<(), CryptoError> {
        #[cfg(feature = "client_parsec")]
        {
            pbkdf2::pbkdf2_hmac::<sha2::Sha512>(password, salt, iterations, out);
            Ok(())
        }
        #[cfg(not(feature = "client_parsec"))]
        {
            let _ = (password, salt, iterations, out);
            Err(CryptoError::FeatureRequired("mysql_common/client_parsec"))
        }
    }

    fn ed25519_public_key(&self, seed: &[u8; 32]) -> Result<[u8; 32], CryptoError> {
        #[cfg(feature = "client_parsec")]
        {
            use ed25519_dalek::SigningKey;

            Ok(SigningKey::from_bytes(seed).verifying_key().to_bytes())
        }
        #[cfg(not(feature = "client_parsec"))]
        {
            let _ = seed;
            Err(CryptoError::FeatureRequired("mysql_common/client_parsec"))
        }
    }

    fn ed25519_sign(&self, seed: &[u8; 32], message: &[u8]) -> Result<[u8; 64], CryptoError> {
        #[cfg(feature = "client_parsec")]
        {
            use ed25519_dalek::{Signer, SigningKey};

            Ok(SigningKey::from_bytes(seed).sign(message).to_bytes())
        }
        #[cfg(not(feature = "client_parsec"))]
        {
            let _ = (seed, message);
            Err(CryptoError::FeatureRequired("mysql_common/client_parsec"))
        }
    }

    fn fill_random(&self, buf: &mut [u8]) -> Result<(), CryptoError> {
        getrandom::fill(buf).map_err(|err| CryptoError::Other(Box::new(err)))
    }
}

#[cfg(all(test, not(feature = "client_parsec")))]
mod test {
    use super::*;

    #[test]
    fn ed25519_and_pbkdf2_require_client_parsec() {
        let provider = BuiltinCrypto;
        let mut derived_key = [0_u8; 32];

        assert!(matches!(
            provider.pbkdf2_hmac_sha512(b"password", b"salt", 1024, &mut derived_key),
            Err(CryptoError::FeatureRequired("mysql_common/client_parsec"))
        ));
        assert!(matches!(
            provider.ed25519_public_key(&[0; 32]),
            Err(CryptoError::FeatureRequired("mysql_common/client_parsec"))
        ));
        assert!(matches!(
            provider.ed25519_sign(&[0; 32], b"message"),
            Err(CryptoError::FeatureRequired("mysql_common/client_parsec"))
        ));
    }
}
