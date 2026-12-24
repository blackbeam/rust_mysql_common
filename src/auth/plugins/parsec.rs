use std::sync::Arc;

#[cfg(feature = "client_parsec")]
use std::fmt;

use crate::crypto::provider::CryptoProvider;

#[cfg(feature = "client_parsec")]
use crate::crypto::provider::CryptoError;

pub const CHALLENGE_SCRAMBLE_LENGTH: usize = 32;
pub const CHALLENGE_SALT_LENGTH: usize = 18;
pub const AUTH_STRING_LENGTH: usize = 2 + CHALLENGE_SALT_LENGTH;
#[cfg(feature = "client_parsec")]
const PUBLIC_KEY_LENGTH: usize = 32;
#[cfg(feature = "client_parsec")]
const SIGNATURE_LENGTH: usize = 64;

/// MariaDB `parsec` authentication.
///
/// Requires [`CryptoProvider::pbkdf2_hmac_sha512`],
/// [`CryptoProvider::ed25519_public_key`], [`CryptoProvider::ed25519_sign`] and
/// [`CryptoProvider::fill_random`].
#[cfg_attr(docsrs, doc(cfg(feature = "client_parsec")))]
#[cfg(feature = "client_parsec")]
#[derive(Default)]
pub struct Parsec {
    state: State,
    provider: Option<Arc<dyn CryptoProvider>>,
}

#[cfg(feature = "client_parsec")]
impl fmt::Debug for Parsec {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Parsec")
            .field("state", &self.state)
            .field("has_crypto_provider", &self.provider.is_some())
            .finish()
    }
}

#[cfg(feature = "client_parsec")]
impl Parsec {
    /// Creates a plugin that derives and signs the Parsec response with the
    /// given provider.
    ///
    /// This allows to use the plugin without the `builtin_crypto` feature, for
    /// example with a custom PBKDF2 and Ed25519 implementation.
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

#[cfg(feature = "client_parsec")]
#[derive(Debug, Default, Clone, Copy)]
enum State {
    #[default]
    /// Reads server scramble and responds with an empty packet.
    ///
    /// Goes to `Step2`
    Init,
    /// Generates client secret and actual plugin response
    ///
    /// Goes to `Done`
    Step2 {
        server_scramble: [u8; CHALLENGE_SCRAMBLE_LENGTH],
    },
    Done {
        /// In case of the Parsec plugin the "zero-config TLS" shared secret
        /// is auth string followed by the derived public key
        password_hash: [u8; AUTH_STRING_LENGTH + PUBLIC_KEY_LENGTH],
    },
}

#[cfg(feature = "client_parsec")]
fn plugin_error(err: CryptoError) -> super::Error {
    match err {
        CryptoError::FeatureRequired(feature) => super::Error::FeatureRequired(feature),
        other => super::Error::Other(Box::new(other)),
    }
}

/// MariaDB `parsec` authentication.
///
/// This implementation is a stub unless the `client_parsec` feature is
/// enabled.
#[cfg(not(feature = "client_parsec"))]
#[derive(Debug, Default)]
pub struct Parsec(());

#[cfg(not(feature = "client_parsec"))]
impl Parsec {
    pub(crate) fn new(_provider: Option<Arc<dyn CryptoProvider>>) -> Self {
        Self(())
    }
}

#[cfg(not(feature = "client_parsec"))]
impl super::ChallengeResponsePlugin for Parsec {
    fn run<C: super::Context>(
        &mut self,
        _ctx: C,
        _challenge: &[u8],
    ) -> Result<super::Response, super::Error> {
        Err(super::Error::FeatureRequired("mysql_common/client_parsec"))
    }

    fn password_hash<C: super::Context>(&self, _ctx: C) -> Option<Vec<u8>> {
        None
    }
}

#[cfg_attr(docsrs, doc(cfg(feature = "client_parsec")))]
#[cfg(feature = "client_parsec")]
impl super::ChallengeResponsePlugin for Parsec {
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
                let Ok(server_scramble) = <[u8; CHALLENGE_SCRAMBLE_LENGTH]>::try_from(challenge)
                else {
                    return Err(super::Error::Challenge);
                };

                self.state = State::Step2 { server_scramble };

                Ok(super::Response::next_empty())
            }
            State::Step2 { server_scramble } => {
                let Ok(auth_string) = AuthString::try_from_slice(challenge) else {
                    return Err(super::Error::Challenge);
                };

                // This is the server nonce[0..32] + client nonce[32..64] + signature buffer[64..128]
                // [0..64] - is the message we will need to sign. [32..] - (client nonce + signature)
                // that will be sent to server
                let mut message_and_signature =
                    [0_u8; CHALLENGE_SCRAMBLE_LENGTH * 2 + SIGNATURE_LENGTH];

                // copy server scramble
                message_and_signature[..CHALLENGE_SCRAMBLE_LENGTH]
                    .copy_from_slice(&server_scramble);
                // generate client scramble
                provider
                    .fill_random(
                        &mut message_and_signature
                            [CHALLENGE_SCRAMBLE_LENGTH..CHALLENGE_SCRAMBLE_LENGTH * 2],
                    )
                    .map_err(plugin_error)?;

                // derive the key
                let mut derived_key = [0_u8; 32];
                provider
                    .pbkdf2_hmac_sha512(
                        ctx.pass(),
                        auth_string.salt(),
                        auth_string.iterations(),
                        &mut derived_key,
                    )
                    .map_err(plugin_error)?;

                let signature = provider
                    .ed25519_sign(&derived_key, &message_and_signature[..64])
                    .map_err(plugin_error)?;
                message_and_signature[64..].copy_from_slice(&signature);

                let public_key = provider
                    .ed25519_public_key(&derived_key)
                    .map_err(plugin_error)?;

                let mut password_hash = [0_u8; AUTH_STRING_LENGTH + PUBLIC_KEY_LENGTH];
                password_hash[..AUTH_STRING_LENGTH].copy_from_slice(auth_string.as_bytes());
                password_hash[AUTH_STRING_LENGTH..].copy_from_slice(&public_key);

                self.state = State::Done { password_hash };

                Ok(super::Response::last(message_and_signature[32..].to_vec()))
            }
            State::Done { .. } => Err(super::Error::Logic),
        }
    }

    fn password_hash<C: super::Context>(&self, _ctx: C) -> Option<Vec<u8>> {
        if let State::Done { password_hash } = self.state {
            Some(password_hash.to_vec())
        } else {
            None
        }
    }
}

#[cfg(feature = "client_parsec")]
#[derive(Debug, thiserror::Error)]
enum AuthStringError {
    #[error("Size mismatch")]
    SizeMismatch,
    #[error("Unknown algorithm")]
    UnknownAlgorithm,
    #[error("Wrong iterations factor")]
    WrongFactor,
}

#[cfg(feature = "client_parsec")]
#[repr(C, packed)]
struct AuthString {
    algorithm: u8,
    factor: u8,
    salt: [u8; CHALLENGE_SALT_LENGTH],
}

#[cfg(feature = "client_parsec")]
impl AuthString {
    const fn as_bytes(&self) -> &[u8; AUTH_STRING_LENGTH] {
        // SAFETY: Self layout is identical to an array of AUTH_STRING_LENGTH bytes
        unsafe { &*(self as *const _ as *const [u8; AUTH_STRING_LENGTH]) }
    }

    const fn try_from_slice(slice: &[u8]) -> Result<&Self, AuthStringError> {
        const {
            assert!(size_of::<Self>() == AUTH_STRING_LENGTH, "invalid layout");
        }

        if slice.len() != AUTH_STRING_LENGTH {
            return Err(AuthStringError::SizeMismatch);
        }

        if slice[0] != b'P' {
            // Unknown algorithm
            return Err(AuthStringError::UnknownAlgorithm);
        }

        if slice[1] > 3 {
            // Invalid number of iterations
            return Err(AuthStringError::WrongFactor);
        }

        // SAFETY: Self layout is identical to an array of AUTH_STRING_LENGTH bytes
        Ok(unsafe { &*(std::ptr::from_ref(slice) as *const Self) })
    }

    const fn iterations(&self) -> u32 {
        1024_u32 << self.factor
    }

    const fn salt(&self) -> &[u8; CHALLENGE_SALT_LENGTH] {
        &self.salt
    }
}

#[cfg(all(test, feature = "client_parsec"))]
mod test {
    use super::*;
    use crate::auth::plugins::{ChallengeResponsePlugin, Context};
    use crate::crypto::provider::CryptoError;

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
            [1; 32]
        }
        fn rsa_encrypt(&self, _data: &[u8], _key: &[u8]) -> Result<Vec<u8>, CryptoError> {
            Err(CryptoError::Unsupported)
        }
        fn pbkdf2_hmac_sha512(
            &self,
            _password: &[u8],
            _salt: &[u8],
            _iterations: u32,
            out: &mut [u8],
        ) -> Result<(), CryptoError> {
            out.fill(9);
            Ok(())
        }
        fn ed25519_public_key(&self, _seed: &[u8; 32]) -> Result<[u8; 32], CryptoError> {
            Ok([6; 32])
        }
        fn ed25519_sign(&self, _seed: &[u8; 32], _message: &[u8]) -> Result<[u8; 64], CryptoError> {
            Ok([5; 64])
        }
        fn fill_random(&self, buf: &mut [u8]) -> Result<(), CryptoError> {
            buf.fill(2);
            Ok(())
        }
    }

    #[test]
    fn should_sign_with_the_supplied_provider() {
        let mut plugin = Parsec::with_crypto_provider(Arc::new(TestProvider));

        let response = plugin.run(Ctx, &[0; CHALLENGE_SCRAMBLE_LENGTH]).unwrap();
        assert_eq!(response, super::super::Response::next_empty());

        let mut challenge = [0_u8; AUTH_STRING_LENGTH];
        challenge[0] = b'P';
        challenge[1] = 0;
        let response = plugin.run(Ctx, &challenge).unwrap();

        let data = response.data().expect("plugin must respond with data");
        assert_eq!(data.len(), CHALLENGE_SCRAMBLE_LENGTH + SIGNATURE_LENGTH);
        assert_eq!(&data[..CHALLENGE_SCRAMBLE_LENGTH], &[2; 32]);
        assert_eq!(&data[CHALLENGE_SCRAMBLE_LENGTH..], &[5; 64]);

        let mut expected_hash = vec![0; AUTH_STRING_LENGTH];
        expected_hash[0] = b'P';
        expected_hash.extend_from_slice(&[6; 32]);
        assert_eq!(plugin.password_hash(Ctx), Some(expected_hash));
    }

    #[cfg(feature = "builtin_crypto")]
    #[test]
    fn should_work_with_the_builtin_provider() {
        let mut plugin = Parsec::default();

        let response = plugin
            .run(Ctx, &[0; CHALLENGE_SCRAMBLE_LENGTH])
            .expect("init step");
        assert_eq!(response, super::super::Response::next_empty());

        let mut challenge = [0_u8; AUTH_STRING_LENGTH];
        challenge[0] = b'P';
        let response = plugin.run(Ctx, &challenge).expect("sign step");
        assert_eq!(
            response.data().map(<[u8]>::len),
            Some(CHALLENGE_SCRAMBLE_LENGTH + SIGNATURE_LENGTH)
        );
        assert!(plugin.password_hash(Ctx).is_some());
    }
}
