use crate::auth::common::xor;

/// Handshake packet scramble length since MySql 4.1
pub const SCRAMBLE_LENGTH: usize = 20;

#[derive(Debug, Default)]
pub struct MysqlNativePassword(());

#[cfg_attr(docsrs, doc(cfg(feature = "crypto")))]
#[cfg(feature = "crypto")]
impl super::ChallengeResponsePlugin for MysqlNativePassword {
    fn run<C: super::Context>(
        &mut self,
        ctx: C,
        challenge: &[u8],
    ) -> Result<super::Response, super::Error> {
        let Ok(nonce) = <&[u8; SCRAMBLE_LENGTH]>::try_from(challenge) else {
            return Err(super::Error::Challenge);
        };

        let response = scramble_native(nonce, ctx.pass())
            .map(|x| x.to_vec())
            .unwrap_or_default();

        Ok(super::Response::last(response))
    }

    fn password_hash<C: super::Context>(&self, ctx: C) -> Option<Vec<u8>> {
        Some(sha1(&[&sha1(&[ctx.pass()])]).to_vec())
    }
}

#[cfg(not(feature = "crypto"))]
impl super::ChallengeResponsePlugin for MysqlNativePassword {
    fn run<C: super::Context>(
        &mut self,
        _ctx: C,
        _challenge: &[u8],
    ) -> Result<super::Response, super::Error> {
        Err(super::Error::FeatureRequired("mysql_common/crypto"))
    }

    fn password_hash<C: super::Context>(&self, _ctx: C) -> Option<Vec<u8>> {
        None
    }
}

/// Scramble algorithm used in mysql_native_password.
///
/// SHA1(password) XOR SHA1(nonce, SHA1(SHA1(password)))
#[cfg_attr(docsrs, doc(cfg(feature = "crypto")))]
#[cfg(feature = "crypto")]
pub fn scramble_native(nonce: &[u8], password: &[u8]) -> Option<[u8; 20]> {
    scramble_native_with(nonce, password, sha1)
}

/// [`scramble_native`] over a caller-supplied SHA-1.
///
/// `sha1` must return the SHA-1 digest of the concatenation of its inputs.
/// This lets the caller compute the scramble with its own digest
/// implementation, for example when the `crypto` feature is disabled.
pub fn scramble_native_with(
    nonce: &[u8],
    password: &[u8],
    sha1: impl Fn(&[&[u8]]) -> [u8; 20],
) -> Option<[u8; 20]> {
    if password.is_empty() {
        return None;
    }

    let stage1 = sha1(&[password]);
    let stage2 = sha1(&[&stage1]);
    Some(xor(stage1, sha1(&[nonce, &stage2])))
}

#[cfg(feature = "crypto")]
fn sha1(parts: &[&[u8]]) -> [u8; 20] {
    use sha1::{Digest, Sha1};

    let mut hasher = Sha1::new();
    for part in parts {
        hasher.update(part);
    }
    hasher.finalize().into()
}

#[cfg(test)]
mod test {
    use super::*;

    #[cfg(feature = "crypto")]
    #[test]
    fn should_compute_scrambled_password() {
        let scr = [
            0x4e, 0x52, 0x33, 0x48, 0x50, 0x3a, 0x71, 0x49, 0x59, 0x61, 0x5f, 0x39, 0x3d, 0x64,
            0x62, 0x3f, 0x53, 0x64, 0x7b, 0x60,
        ];
        let password = [0x47, 0x21, 0x69, 0x64, 0x65, 0x72, 0x32, 0x37];
        let output1 = scramble_native(&scr, &password);
        assert!(output1.is_some());
        assert_eq!(
            output1.unwrap(),
            [
                0x09, 0xcf, 0xf8, 0x85, 0x5e, 0x9e, 0x70, 0x53, 0x40, 0xff, 0x22, 0x70, 0xd8, 0xfb,
                0x9f, 0xad, 0xba, 0x90, 0x6b, 0x70,
            ]
        );
    }

    #[test]
    fn should_use_the_supplied_digest() {
        // A stand-in digest: every byte is the total input length.
        let digest = |parts: &[&[u8]]| [parts.iter().map(|x| x.len()).sum::<usize>() as u8; 20];
        // SHA1(password) = [8; 20], SHA1(SHA1(password)) = [20; 20],
        // SHA1(nonce, [20; 20]) = [40; 20].
        let output = scramble_native_with(&[0; 20], b"password", digest);
        assert_eq!(output, Some([8 ^ 40; 20]));
        assert_eq!(scramble_native_with(&[0; 20], b"", digest), None);
    }
}
