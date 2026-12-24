use std::{fmt, sync::Arc};

use crate::{
    auth::{common::xor, plugins::mysql_native_password::SCRAMBLE_LENGTH},
    crypto::provider::CryptoProvider,
};

use super::sha256_password::encrypt_pass;

const REQUEST_SERVER_KEY: u8 = 0x02;
const FAST_AUTH_SUCCESS: u8 = 0x03;
const PERFORM_FULL_AUTHENTICATION: u8 = 0x04;

/// `caching_sha2_password` authentication.
///
/// Requires [`CryptoProvider::sha256`] for the fast path and
/// [`CryptoProvider::rsa_encrypt`] for full authentication.
#[derive(Default)]
pub struct CachingSha2Password {
    state: State,
    provider: Option<Arc<dyn CryptoProvider>>,
}

impl CachingSha2Password {
    /// Creates a plugin that computes the scrambles and encrypts the password
    /// with the given provider.
    ///
    /// This allows to use the plugin without the `builtin_crypto` feature, for example
    /// with a custom crypto implementation.
    pub fn with_crypto_provider(provider: Arc<dyn CryptoProvider>) -> Self {
        Self::new(Some(provider))
    }

    pub(crate) fn new(provider: Option<Arc<dyn CryptoProvider>>) -> Self {
        Self {
            state: State::default(),
            provider,
        }
    }
}

impl fmt::Debug for CachingSha2Password {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("CachingSha2Password")
            .field("state", &self.state)
            .field("has_crypto_provider", &self.provider.is_some())
            .finish()
    }
}

#[derive(Debug, Default, Clone, Copy)]
enum State {
    /// Waiting for initial handshake scramble
    ///
    /// * goes to `Done` on empty password
    /// * goes to `Step2` otherwise
    #[default]
    Init,
    /// Waiting for cache state from the server
    ///
    /// * goes to `Done` if password is cached or if server key is known
    /// * goes to `Step3` otherwise
    Step2,
    /// Waiting for public key from the server
    ///
    /// * goes to `Done`
    Step3,
    /// Authentication done.
    Done,
}

impl super::ChallengeResponsePlugin for CachingSha2Password {
    fn run<C: super::Context>(
        &mut self,
        ctx: C,
        challenge: &[u8],
    ) -> Result<super::Response, super::Error> {
        let provider: Option<&dyn CryptoProvider> = match self.provider.as_deref() {
            Some(provider) => Some(provider),
            None => crate::crypto::builtin_crypto_provider(),
        };
        let Some(provider) = provider else {
            return Err(super::Error::FeatureRequired("mysql_common/builtin_crypto"));
        };

        match self.state {
            State::Init => {
                let Ok(scramble) = challenge.try_into() else {
                    return Err(super::Error::Challenge);
                };

                if ctx.pass().is_empty() {
                    self.state = State::Done;
                    return Ok(super::Response::last_empty());
                }

                let response = scramble_sha256(scramble, ctx.pass(), provider)
                    .map(|x| x.to_vec())
                    .unwrap_or_default();

                self.state = State::Step2;
                Ok(super::Response::Next {
                    packet: Some(response),
                })
            }
            State::Step2 => {
                let Ok([cache_state]) = <[u8; 1]>::try_from(challenge) else {
                    return Err(super::Error::Challenge);
                };

                match cache_state {
                    FAST_AUTH_SUCCESS => {
                        // cached
                        self.state = State::Done;
                        Ok(super::Response::last_none())
                    }
                    PERFORM_FULL_AUTHENTICATION => {
                        // not cached
                        if ctx.is_tls_transport() || ctx.is_ipc_transport() {
                            // just send the null-terminated password in case of a secure transport
                            self.state = State::Done;
                            let mut pass = ctx.pass().to_vec();
                            pass.push(0x00);
                            Ok(super::Response::last(pass))
                        } else {
                            if let Some(key) = ctx.server_key_pem() {
                                let encrypted_pass =
                                    encrypt_pass(ctx.pass(), ctx.scramble(), key, provider)?;
                                self.state = State::Done;
                                Ok(super::Response::Last {
                                    packet: Some(encrypted_pass),
                                })
                            } else {
                                // requesting server's public key
                                self.state = State::Step3;
                                Ok(super::Response::next(vec![REQUEST_SERVER_KEY]))
                            }
                        }
                    }
                    _ => Err(super::Error::Challenge),
                }
            }
            State::Step3 => {
                let encrypted_pass = encrypt_pass(ctx.pass(), ctx.scramble(), challenge, provider)?;
                self.state = State::Done;
                Ok(super::Response::Last {
                    packet: Some(encrypted_pass),
                })
            }
            State::Done => Err(super::Error::Logic),
        }
    }

    fn password_hash<C: super::Context>(&self, _ctx: C) -> Option<Vec<u8>> {
        None
    }
}

/// Scramble algorithm used in cached_sha2_password fast path.
///
/// XOR(SHA256(password), SHA256(SHA256(SHA256(password)), nonce))
///
/// Requires [`CryptoProvider::sha256`].
pub fn scramble_sha256(
    nonce: &[u8; SCRAMBLE_LENGTH],
    password: &[u8],
    provider: &dyn CryptoProvider,
) -> Option<[u8; 32]> {
    if password.is_empty() {
        return None;
    }

    let stage1 = provider.sha256(&[password]);
    let stage2 = provider.sha256(&[&stage1]);
    Some(xor(stage1, provider.sha256(&[&stage2, nonce])))
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::auth::plugins::{ChallengeResponsePlugin, Context, Response};
    use crate::crypto::provider::CryptoError;

    #[derive(Clone, Copy)]
    struct Ctx {
        pass: &'static [u8],
        server_key_pem: Option<&'static [u8]>,
    }

    impl Context for Ctx {
        fn pass(&self) -> &[u8] {
            self.pass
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
            self.server_key_pem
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
            let output2 = scramble_sha256(&scr, &password, provider);
            assert!(output2.is_some());
            assert_eq!(
                output2.unwrap(),
                [
                    0x4f, 0x97, 0xbb, 0xfd, 0x20, 0x24, 0x01, 0xc4, 0x2a, 0x69, 0xde, 0xaa, 0xe5,
                    0x3b, 0xda, 0x07, 0x7e, 0xd7, 0x57, 0x85, 0x63, 0xc1, 0xa8, 0x0e, 0xb8, 0x16,
                    0xc8, 0x21, 0x19, 0xb6, 0x8d, 0x2e,
                ]
            );
        }
    }

    struct DigestProvider;

    impl CryptoProvider for DigestProvider {
        fn sha1(&self, _parts: &[&[u8]]) -> [u8; 20] {
            [0; 20]
        }
        fn sha256(&self, parts: &[&[u8]]) -> [u8; 32] {
            // A stand-in digest: the first byte is the first input byte, the
            // rest is the total input length, so the argument order is visible.
            let mut out = [parts.iter().map(|x| x.len()).sum::<usize>() as u8; 32];
            out[0] = parts[0][0];
            out
        }
        fn rsa_encrypt(&self, _data: &[u8], _key: &[u8]) -> Result<Vec<u8>, CryptoError> {
            Err(CryptoError::Unsupported)
        }
    }

    #[test]
    fn should_use_the_supplied_digest() {
        // SHA256(password) = [b'p', 8, ..], SHA256(SHA256(password)) = [b'p', 32, ..],
        // SHA256(SHA256(SHA256(password)), nonce) = [b'p', 52, ..].
        let mut expected = [8 ^ 52; 32];
        expected[0] = 0;
        let output = scramble_sha256(&[0; SCRAMBLE_LENGTH], b"password", &DigestProvider);
        assert_eq!(output, Some(expected));
        assert_eq!(
            scramble_sha256(&[0; SCRAMBLE_LENGTH], b"", &DigestProvider),
            None
        );
    }

    #[test]
    fn should_use_the_supplied_provider() {
        let mut plugin = CachingSha2Password::with_crypto_provider(Arc::new(TestProvider));
        let ctx = Ctx {
            pass: b"password",
            server_key_pem: None,
        };

        let response = plugin.run(ctx, &[0; SCRAMBLE_LENGTH]).unwrap();
        // The provider digest is constant, so the two XOR operands are equal.
        assert_eq!(response, Response::next(vec![0; 32]));
        assert_eq!(
            response,
            Response::Next {
                packet: Some(vec![0; 32])
            }
        );
    }

    #[test]
    fn should_encrypt_with_the_supplied_provider() {
        let mut plugin = CachingSha2Password::with_crypto_provider(Arc::new(TestProvider));
        // Move the plugin to the full authentication step.
        let ctx = Ctx {
            pass: b"password",
            server_key_pem: Some(b"key"),
        };
        plugin.run(ctx, &[0; SCRAMBLE_LENGTH]).unwrap();

        let response = plugin.run(ctx, &[PERFORM_FULL_AUTHENTICATION]).unwrap();
        // The test provider encrypts by returning the input unchanged: the
        // null-terminated password XORed with the zero scramble.
        assert_eq!(response.data(), Some(&b"password\0"[..]));
    }
}
