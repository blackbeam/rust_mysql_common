use std::{fmt, sync::Arc};

use crate::{auth::common::xor, crypto::provider::CryptoProvider};

/// Handshake packet scramble length since MySql 4.1
pub const SCRAMBLE_LENGTH: usize = 20;

/// `mysql_native_password` authentication.
///
/// Requires [`CryptoProvider::sha1`].
#[derive(Default)]
pub struct MysqlNativePassword {
    provider: Option<Arc<dyn CryptoProvider>>,
}

impl MysqlNativePassword {
    /// Creates a plugin that computes the scramble with the given provider.
    ///
    /// This allows to use the plugin without the `builtin_crypto` feature, for example
    /// with a custom digest implementation.
    pub fn with_crypto_provider(provider: Arc<dyn CryptoProvider>) -> Self {
        Self::new(Some(provider))
    }

    pub(crate) fn new(provider: Option<Arc<dyn CryptoProvider>>) -> Self {
        Self { provider }
    }

    fn provider(&self) -> Option<&dyn CryptoProvider> {
        match self.provider.as_deref() {
            Some(provider) => Some(provider),
            None => crate::crypto::builtin_crypto_provider(),
        }
    }
}

impl fmt::Debug for MysqlNativePassword {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("MysqlNativePassword")
            .field("has_crypto_provider", &self.provider.is_some())
            .finish()
    }
}

impl super::ChallengeResponsePlugin for MysqlNativePassword {
    fn run<C: super::Context>(
        &mut self,
        ctx: C,
        challenge: &[u8],
    ) -> Result<super::Response, super::Error> {
        let Some(provider) = self.provider() else {
            return Err(super::Error::FeatureRequired("mysql_common/builtin_crypto"));
        };

        let Ok(nonce) = <&[u8; SCRAMBLE_LENGTH]>::try_from(challenge) else {
            return Err(super::Error::Challenge);
        };

        let response = scramble_native(nonce, ctx.pass(), provider)
            .map(|x| x.to_vec())
            .unwrap_or_default();

        Ok(super::Response::last(response))
    }

    fn password_hash<C: super::Context>(&self, ctx: C) -> Option<Vec<u8>> {
        let provider = self.provider()?;
        let stage1 = provider.sha1(&[ctx.pass()]);
        Some(provider.sha1(&[&stage1]).to_vec())
    }
}

/// Scramble algorithm used in mysql_native_password.
///
/// SHA1(password) XOR SHA1(nonce, SHA1(SHA1(password)))
///
/// Requires [`CryptoProvider::sha1`].
pub fn scramble_native(
    nonce: &[u8],
    password: &[u8],
    provider: &dyn CryptoProvider,
) -> Option<[u8; 20]> {
    if password.is_empty() {
        return None;
    }

    let stage1 = provider.sha1(&[password]);
    let stage2 = provider.sha1(&[&stage1]);
    Some(xor(stage1, provider.sha1(&[nonce, &stage2])))
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::auth::plugins::{ChallengeResponsePlugin, Context, Response};
    use crate::crypto::provider::{CryptoError, CryptoProvider};

    #[derive(Clone, Copy)]
    struct Ctx;

    impl Context for Ctx {
        fn pass(&self) -> &[u8] {
            b"password"
        }
        fn is_ipc_transport(&self) -> bool {
            false
        }
        fn is_tls_transport(&self) -> bool {
            false
        }
        fn scramble(&self) -> &[u8] {
            &[0; 20]
        }
        fn server_key_pem(&self) -> Option<&[u8]> {
            None
        }
    }

    struct TestProvider;

    impl CryptoProvider for TestProvider {
        fn sha1(&self, _parts: &[&[u8]]) -> [u8; 20] {
            [7; 20]
        }
        fn sha256(&self, _parts: &[&[u8]]) -> [u8; 32] {
            [3; 32]
        }
        fn rsa_encrypt(&self, data: &[u8], _server_key_pem: &[u8]) -> Result<Vec<u8>, CryptoError> {
            Ok(data.to_vec())
        }
    }

    #[test]
    fn should_compute_scrambled_password() {
        #[cfg(feature = "builtin_crypto")]
        {
            let scr = [
                0x4e, 0x52, 0x33, 0x48, 0x50, 0x3a, 0x71, 0x49, 0x59, 0x61, 0x5f, 0x39, 0x3d, 0x64,
                0x62, 0x3f, 0x53, 0x64, 0x7b, 0x60,
            ];
            let password = [0x47, 0x21, 0x69, 0x64, 0x65, 0x72, 0x32, 0x37];
            let provider = crate::crypto::builtin_crypto_provider()
                .expect("built-in provider is available with the feature");
            let output1 = scramble_native(&scr, &password, provider);
            assert!(output1.is_some());
            assert_eq!(
                output1.unwrap(),
                [
                    0x09, 0xcf, 0xf8, 0x85, 0x5e, 0x9e, 0x70, 0x53, 0x40, 0xff, 0x22, 0x70, 0xd8,
                    0xfb, 0x9f, 0xad, 0xba, 0x90, 0x6b, 0x70,
                ]
            );
        }
    }

    struct DigestProvider;

    impl CryptoProvider for DigestProvider {
        fn sha1(&self, parts: &[&[u8]]) -> [u8; 20] {
            // A stand-in digest: every byte is the total input length.
            [parts.iter().map(|x| x.len()).sum::<usize>() as u8; 20]
        }
        fn sha256(&self, _parts: &[&[u8]]) -> [u8; 32] {
            [0; 32]
        }
        fn rsa_encrypt(&self, _data: &[u8], _key: &[u8]) -> Result<Vec<u8>, CryptoError> {
            Err(CryptoError::Unsupported)
        }
    }

    #[test]
    fn should_use_the_supplied_digest() {
        // SHA1(password) = [8; 20], SHA1(SHA1(password)) = [20; 20],
        // SHA1(nonce, [20; 20]) = [40; 20].
        let output = scramble_native(&[0; 20], b"password", &DigestProvider);
        assert_eq!(output, Some([8 ^ 40; 20]));
        assert_eq!(scramble_native(&[0; 20], b"", &DigestProvider), None);
    }

    #[test]
    fn should_use_the_supplied_provider() {
        let mut plugin = MysqlNativePassword::with_crypto_provider(Arc::new(TestProvider));

        let response = plugin.run(Ctx, &[0; SCRAMBLE_LENGTH]).unwrap();
        // The provider digest is constant, so the two XOR operands are equal.
        assert_eq!(response, Response::last(vec![0; 20]));
        assert_eq!(plugin.password_hash(Ctx), Some(vec![7; 20]));
    }
}
