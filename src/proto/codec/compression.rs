// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! Compression algorithm selection for the compressed protocol.

use crate::constants::CapabilityFlags;

use super::error::PacketCodecError;

/// Compression algorithm used for the compressed protocol.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CompressionAlgorithm {
    /// zlib/deflate (`CLIENT_COMPRESS`).
    Zlib,
    /// zstd (`CLIENT_ZSTD_COMPRESSION_ALGORITHM`).
    Zstd,
}

impl CompressionAlgorithm {
    /// Returns the Cargo feature that provides this algorithm.
    pub const fn feature(self) -> &'static str {
        match self {
            Self::Zlib => "compression-zlib",
            Self::Zstd => "compression-zstd",
        }
    }

    /// Returns the capability flag that negotiates this algorithm.
    ///
    /// zlib is negotiated with `CLIENT_COMPRESS`, zstd with
    /// `CLIENT_ZSTD_COMPRESSION_ALGORITHM`. If both flags are set by the
    /// client, MySQL uses zlib, so use only one flag per connection.
    pub const fn capability(self) -> CapabilityFlags {
        match self {
            Self::Zlib => CapabilityFlags::CLIENT_COMPRESS,
            Self::Zstd => CapabilityFlags::CLIENT_ZSTD_COMPRESSION_ALGORITHM,
        }
    }

    /// Returns `true` if the Cargo feature for this algorithm is enabled.
    pub const fn is_available(self) -> bool {
        match self {
            Self::Zlib => cfg!(feature = "compression-zlib"),
            Self::Zstd => cfg!(feature = "compression-zstd"),
        }
    }
}

/// Compression configuration of the compressed protocol.
///
/// The algorithm is negotiated per connection: zlib with
/// `CLIENT_COMPRESS`, zstd with `CLIENT_ZSTD_COMPRESSION_ALGORITHM` (see
/// [`CompressionAlgorithm::capability`]). It is not encoded in individual
/// compressed packets, so the receiver has to use the negotiated algorithm.
/// If both capability flags are set by the client, MySQL picks zlib.
///
/// zstd levels are `1..=22` with the default `3`, zlib levels are `0..=9`
/// with the default `6`.
///
/// # `Compression::None`
///
/// [`Compression::None`] uses the compressed protocol framing with uncompressed
/// payloads (the *length of payload before compression* header field is zero).
/// Incoming compressed payloads are still decoded: with `compression-zlib`
/// enabled it behaves like [`Compression::Zlib(0)`](Compression::Zlib) for
/// decompression, and in a zstd-only build it decodes zstd payloads.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Compression {
    /// Compressed framing without payload compression.
    ///
    /// Outgoing payloads are sent uncompressed; incoming compressed payloads
    /// are decoded as zlib when `compression-zlib` is enabled, and as zstd in
    /// a zstd-only build.
    None,
    /// zlib with the given level (`0..=9`).
    Zlib(u32),
    /// zstd with the given level (`1..=22`).
    Zstd(i32),
}

impl Compression {
    /// Compressed framing without payload compression.
    pub const fn none() -> Self {
        Self::None
    }

    /// zlib compression with the given level (`0..=9`).
    pub const fn zlib(level: u32) -> Self {
        Self::Zlib(level)
    }

    /// zstd compression with the given level (`1..=22`).
    pub const fn zstd(level: i32) -> Self {
        Self::Zstd(level)
    }

    /// Compatibility constructor for zlib compression.
    pub const fn new(level: u32) -> Self {
        Self::Zlib(level)
    }

    /// Compatibility shortcut for zlib level 1.
    pub const fn fast() -> Self {
        Self::Zlib(1)
    }

    /// Compatibility shortcut for zlib level 9.
    pub const fn best() -> Self {
        Self::Zlib(9)
    }

    /// The default configuration of the enabled algorithm.
    ///
    /// This is zlib level 6, or zstd level 3 in a zstd-only build.
    pub const fn default() -> Self {
        #[cfg(feature = "compression-zlib")]
        {
            Self::Zlib(6)
        }
        #[cfg(all(not(feature = "compression-zlib"), feature = "compression-zstd"))]
        {
            Self::Zstd(3)
        }
        #[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
        {
            Self::None
        }
    }

    /// Returns the selected algorithm, if payloads are to be compressed.
    pub const fn algorithm(self) -> Option<CompressionAlgorithm> {
        match self {
            Self::None => None,
            Self::Zlib(_) => Some(CompressionAlgorithm::Zlib),
            Self::Zstd(_) => Some(CompressionAlgorithm::Zstd),
        }
    }

    /// Returns the compression level for the selected algorithm.
    pub const fn level(self) -> Option<i32> {
        match self {
            Self::None => None,
            Self::Zlib(level) => Some(level as i32),
            Self::Zstd(level) => Some(level),
        }
    }

    /// Returns the capability flag that negotiates this configuration, if any.
    ///
    /// This is `Some(CLIENT_COMPRESS)` for [`Compression::Zlib`] and
    /// `Some(CLIENT_ZSTD_COMPRESSION_ALGORITHM)` for [`Compression::Zstd`].
    /// [`Compression::None`] is a framing-only configuration: it returns the
    /// flag of the algorithm whose inflater it uses (`CLIENT_COMPRESS` when
    /// `compression-zlib` is enabled, otherwise the zstd flag).
    pub const fn capability(self) -> Option<CapabilityFlags> {
        match self.algorithm() {
            Some(algorithm) => Some(algorithm.capability()),
            None => {
                #[cfg(feature = "compression-zlib")]
                {
                    Some(CompressionAlgorithm::Zlib.capability())
                }
                #[cfg(all(not(feature = "compression-zlib"), feature = "compression-zstd"))]
                {
                    Some(CompressionAlgorithm::Zstd.capability())
                }
                #[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
                {
                    None
                }
            }
        }
    }

    /// Returns `true` if this configuration can be used in this build.
    pub const fn is_available(self) -> bool {
        match self.algorithm() {
            Some(algorithm) => algorithm.is_available(),
            None => cfg!(any(
                feature = "compression-zlib",
                feature = "compression-zstd"
            )),
        }
    }

    /// Checks that the compression level is in range.
    ///
    /// Returns `self` if it is valid, otherwise
    /// [`PacketCodecError::InvalidCompressionLevel`].
    pub fn validate(self) -> Result<Self, PacketCodecError> {
        match self {
            Self::None => Ok(self),
            Self::Zlib(level) if level <= 9 => Ok(self),
            Self::Zstd(level) if (1..=22).contains(&level) => Ok(self),
            _ => Err(PacketCodecError::InvalidCompressionLevel),
        }
    }
}

#[allow(clippy::derivable_impls)] // differs per feature set
impl Default for Compression {
    fn default() -> Self {
        #[cfg(feature = "compression-zlib")]
        {
            Self::Zlib(6)
        }
        #[cfg(all(not(feature = "compression-zlib"), feature = "compression-zstd"))]
        {
            Self::Zstd(3)
        }
        #[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
        {
            Self::None
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn capability_flags() {
        assert_eq!(
            CompressionAlgorithm::Zlib.capability(),
            CapabilityFlags::CLIENT_COMPRESS
        );
        assert_eq!(
            CompressionAlgorithm::Zstd.capability(),
            CapabilityFlags::CLIENT_ZSTD_COMPRESSION_ALGORITHM
        );
        assert_eq!(
            Compression::zlib(6).capability(),
            Some(CapabilityFlags::CLIENT_COMPRESS)
        );
        assert_eq!(
            Compression::zstd(3).capability(),
            Some(CapabilityFlags::CLIENT_ZSTD_COMPRESSION_ALGORITHM)
        );
    }

    #[test]
    fn availability_matches_features() {
        assert_eq!(
            CompressionAlgorithm::Zlib.is_available(),
            cfg!(feature = "compression-zlib")
        );
        assert_eq!(
            CompressionAlgorithm::Zstd.is_available(),
            cfg!(feature = "compression-zstd")
        );
        assert_eq!(
            Compression::zlib(6).is_available(),
            cfg!(feature = "compression-zlib")
        );
        assert_eq!(
            Compression::zstd(3).is_available(),
            cfg!(feature = "compression-zstd")
        );
        assert_eq!(
            Compression::none().is_available(),
            cfg!(any(
                feature = "compression-zlib",
                feature = "compression-zstd"
            ))
        );
    }

    #[test]
    fn default_uses_an_available_algorithm() {
        if cfg!(feature = "compression-zlib") {
            assert_eq!(Compression::default(), Compression::Zlib(6));
        } else if cfg!(feature = "compression-zstd") {
            assert_eq!(Compression::default(), Compression::Zstd(3));
        } else {
            assert_eq!(Compression::default(), Compression::None);
        }
    }

    #[test]
    fn validate_checks_level_ranges() {
        assert_eq!(
            Compression::zlib(0).validate().unwrap(),
            Compression::Zlib(0)
        );
        assert_eq!(
            Compression::zlib(9).validate().unwrap(),
            Compression::Zlib(9)
        );
        assert!(Compression::zlib(10).validate().is_err());
        assert_eq!(
            Compression::zstd(1).validate().unwrap(),
            Compression::Zstd(1)
        );
        assert_eq!(
            Compression::zstd(22).validate().unwrap(),
            Compression::Zstd(22)
        );
        assert!(Compression::zstd(0).validate().is_err());
        assert!(Compression::zstd(23).validate().is_err());
        assert_eq!(Compression::none().validate().unwrap(), Compression::None);
    }
}
