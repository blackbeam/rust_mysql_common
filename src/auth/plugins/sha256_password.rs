use std::{fmt, sync::Arc};

use crate::crypto::provider::{CryptoError, CryptoProvider};

const REQUEST_SERVER_KEY: u8 = 0x01;
const SCRAMBLE_LENGTH: usize = 20;

/// `sha256_password` authentication.
///
/// Requires [`CryptoProvider::rsa_encrypt`].
#[derive(Default)]
pub struct Sha256Password {
    state: State,
    provider: Option<Arc<dyn CryptoProvider>>,
}

impl Sha256Password {
    /// Creates a plugin that encrypts the password with the given provider.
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

impl fmt::Debug for Sha256Password {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Sha256Password")
            .field("state", &self.state)
            .field("has_crypto_provider", &self.provider.is_some())
            .finish()
    }
}

#[derive(Debug, Default, Clone, Copy)]
enum State {
    #[default]
    /// Expects server nonce
    ///
    /// * goes to `Done` on empty password, TLS transport or known server key
    /// * goes to `Step2` otherwise
    Init,
    /// Expects server key
    ///
    /// * goes to `Done`
    Step2 {
        /// sha256_password preferes plugin scramble over handshake scramble
        plugin_scramble: [u8; SCRAMBLE_LENGTH],
    },
    Done,
}

impl super::ChallengeResponsePlugin for Sha256Password {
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
                let Ok(plugin_scramble) = <&[u8; SCRAMBLE_LENGTH]>::try_from(challenge) else {
                    return Err(super::Error::Challenge);
                };

                if ctx.pass().is_empty() {
                    self.state = State::Done;
                    return Ok(super::Response::last_empty());
                }

                if ctx.is_tls_transport() {
                    // just send the null-terminated password in case of a secure transport
                    self.state = State::Done;
                    let mut pass = ctx.pass().to_vec();
                    pass.push(0x00);
                    return Ok(super::Response::last(pass));
                }

                if let Some(key) = ctx.server_key_pem() {
                    let encrypted_pass = encrypt_pass(ctx.pass(), plugin_scramble, key, provider)?;
                    self.state = State::Done;
                    Ok(super::Response::last(encrypted_pass))
                } else {
                    // requesting server's public key
                    self.state = State::Step2 {
                        plugin_scramble: *plugin_scramble,
                    };
                    Ok(super::Response::next(vec![REQUEST_SERVER_KEY]))
                }
            }
            State::Step2 {
                plugin_scramble: server_nonce,
            } => {
                let encrypted_pass = encrypt_pass(ctx.pass(), &server_nonce, challenge, provider)?;
                self.state = State::Done;
                Ok(super::Response::last(encrypted_pass))
            }
            State::Done => Err(super::Error::Logic),
        }
    }

    fn password_hash<C: super::Context>(&self, _ctx: C) -> Option<Vec<u8>> {
        None
    }
}

/// Encrypts the password for the full authentication step of
/// `sha256_password` and `caching_sha2_password`.
///
/// The password is null-terminated and XORed with `scramble`, then encrypted
/// with the RSA public key from `server_key_pem` (PKCS#1 OAEP) using
/// [`CryptoProvider::rsa_encrypt`].
///
/// Returns [`Error::Challenge`](super::Error::Challenge) if the server key can
/// not be used.
pub fn encrypt_pass(
    pass: &[u8],
    scramble: &[u8],
    key: &[u8],
    provider: &dyn CryptoProvider,
) -> Result<Vec<u8>, super::Error> {
    let mut pass = pass.to_vec();
    pass.push(0x00);

    for (i, c) in pass.iter_mut().enumerate() {
        *(c) ^= scramble[i % scramble.len()];
    }

    match provider.rsa_encrypt(&pass, key) {
        Ok(encrypted_pass) => Ok(encrypted_pass),
        Err(CryptoError::BadKey) => Err(super::Error::Challenge),
        Err(CryptoError::Unsupported) => {
            Err(super::Error::Other(Box::new(CryptoError::Unsupported)))
        }
        Err(CryptoError::FeatureRequired(feature)) => Err(super::Error::FeatureRequired(feature)),
        Err(CryptoError::Other(e)) => Err(super::Error::Other(e)),
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::auth::plugins::{ChallengeResponsePlugin, Context};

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
    fn should_encrypt_with_the_supplied_provider() {
        let mut plugin = Sha256Password::with_crypto_provider(Arc::new(TestProvider));
        let ctx = Ctx {
            pass: b"password",
            server_key_pem: Some(b"key"),
        };

        let response = plugin.run(ctx, &[0; SCRAMBLE_LENGTH]).unwrap();
        // The test provider encrypts by returning the input unchanged: the
        // null-terminated password XORed with the zero scramble.
        assert_eq!(response.data(), Some(&b"password\0"[..]));
    }
}
