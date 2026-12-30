// Copyright (c) 2017 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! Compressed MySql protocol support.
//!
//! This module is only compiled when at least one compression backend is
//! enabled.

use byteorder::{ByteOrder, LittleEndian};
use bytes::{Buf, BufMut, BytesMut};

use std::{
    cmp::{max, min},
    io,
    num::NonZeroUsize,
};

#[cfg(feature = "compression-zlib")]
mod zlib;
#[cfg(feature = "compression-zstd")]
mod zstd;

use super::{BytesMutExt, ChunkInfo, Compression, PacketCodecError, PlainPacketCodec};
use crate::constants::{DEFAULT_MAX_ALLOWED_PACKET, MAX_PAYLOAD_LEN, MIN_COMPRESS_LENGTH};

pub(super) trait Compressor {
    fn compress(&mut self, input: &[u8]) -> io::Result<Option<usize>>;
    fn output(&self) -> &[u8];
}

pub(super) trait Decompressor {
    fn decompress(&mut self, input: &[u8], expected_len: usize) -> io::Result<()>;
    fn output(&self) -> &[u8];
}

pub(super) fn clear_scratch(buf: &mut Vec<u8>) {
    #[cfg(feature = "zeroize")]
    zeroize::Zeroize::zeroize(buf);
    buf.clear();
}

enum Deflater {
    #[cfg(feature = "compression-zlib")]
    Zlib(zlib::ZlibCompressor),
    #[cfg(feature = "compression-zstd")]
    Zstd(zstd::ZstdCompressor),
}

impl Deflater {
    fn new(compression: Compression) -> Result<Self, PacketCodecError> {
        match compression {
            Compression::None => Err(PacketCodecError::InvalidCompressionLevel),
            #[cfg(feature = "compression-zlib")]
            Compression::Zlib(level) => Ok(Self::Zlib(zlib::ZlibCompressor::new(level))),
            #[cfg(feature = "compression-zstd")]
            Compression::Zstd(level) => Ok(Self::Zstd(
                zstd::ZstdCompressor::new(level).map_err(PacketCodecError::Io)?,
            )),
            #[cfg(not(feature = "compression-zlib"))]
            Compression::Zlib(_) => Err(PacketCodecError::FeatureRequired("compression-zlib")),
            #[cfg(not(feature = "compression-zstd"))]
            Compression::Zstd(_) => Err(PacketCodecError::FeatureRequired("compression-zstd")),
        }
    }

    fn compress(&mut self, input: &[u8]) -> io::Result<Option<usize>> {
        match self {
            #[cfg(feature = "compression-zlib")]
            Self::Zlib(x) => x.compress(input),
            #[cfg(feature = "compression-zstd")]
            Self::Zstd(x) => x.compress(input),
        }
    }

    fn output(&self) -> &[u8] {
        match self {
            #[cfg(feature = "compression-zlib")]
            Self::Zlib(x) => x.output(),
            #[cfg(feature = "compression-zstd")]
            Self::Zstd(x) => x.output(),
        }
    }
}

enum Inflater {
    #[cfg(feature = "compression-zlib")]
    Zlib(zlib::ZlibDecompressor),
    #[cfg(feature = "compression-zstd")]
    Zstd(zstd::ZstdDecompressor),
}

impl Inflater {
    fn new(compression: Compression) -> Result<Self, PacketCodecError> {
        match compression {
            // `None` uses compressed framing without outgoing compression, but
            // the peer may still compress its payloads. Decode them with the
            // zlib inflater (the legacy `flate2::Compression::none()` behavior)
            // or with zstd in a zstd-only build.
            Compression::None => Self::new_for_framing_only(),
            #[cfg(feature = "compression-zlib")]
            Compression::Zlib(_) => Ok(Self::Zlib(zlib::ZlibDecompressor::new())),
            #[cfg(feature = "compression-zstd")]
            Compression::Zstd(_) => Ok(Self::Zstd(
                zstd::ZstdDecompressor::new().map_err(PacketCodecError::Io)?,
            )),
            #[cfg(not(feature = "compression-zlib"))]
            Compression::Zlib(_) => Err(PacketCodecError::FeatureRequired("compression-zlib")),
            #[cfg(not(feature = "compression-zstd"))]
            Compression::Zstd(_) => Err(PacketCodecError::FeatureRequired("compression-zstd")),
        }
    }

    fn new_for_framing_only() -> Result<Self, PacketCodecError> {
        #[cfg(feature = "compression-zlib")]
        {
            Ok(Self::Zlib(zlib::ZlibDecompressor::new()))
        }
        #[cfg(all(not(feature = "compression-zlib"), feature = "compression-zstd"))]
        {
            Ok(Self::Zstd(
                zstd::ZstdDecompressor::new().map_err(PacketCodecError::Io)?,
            ))
        }
        #[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
        {
            Err(PacketCodecError::FeatureRequired(
                "compression-zlib or compression-zstd",
            ))
        }
    }

    fn decompress(&mut self, input: &[u8], expected_len: usize) -> io::Result<()> {
        match self {
            #[cfg(feature = "compression-zlib")]
            Self::Zlib(x) => x.decompress(input, expected_len),
            #[cfg(feature = "compression-zstd")]
            Self::Zstd(x) => x.decompress(input, expected_len),
        }
    }

    fn output(&self) -> &[u8] {
        match self {
            #[cfg(feature = "compression-zlib")]
            Self::Zlib(x) => x.output(),
            #[cfg(feature = "compression-zstd")]
            Self::Zstd(x) => x.output(),
        }
    }
}

/// Will compress all data from `src` to `dst`.
///
/// Compressed packets will start with given `seq_id`. Resulting sequence id will be returned.
#[cfg_attr(
    docsrs,
    doc(cfg(any(feature = "compression-zlib", feature = "compression-zstd")))
)]
pub fn compress(
    seq_id: u8,
    compression: Compression,
    max_allowed_packet: usize,
    src: &mut BytesMut,
    dst: &mut BytesMut,
) -> Result<u8, PacketCodecError> {
    compression.validate()?;
    let deflater = match compression.algorithm() {
        Some(_) => Some(Deflater::new(compression)?),
        None => None,
    };
    compress_with(
        seq_id,
        compression,
        &mut { deflater },
        max_allowed_packet,
        src,
        dst,
    )
}

fn compress_with(
    mut seq_id: u8,
    compression: Compression,
    deflater: &mut Option<Deflater>,
    max_allowed_packet: usize,
    src: &mut BytesMut,
    dst: &mut BytesMut,
) -> Result<u8, PacketCodecError> {
    if src.is_empty() {
        return Ok(0);
    }

    for chunk in src.chunks(min(MAX_PAYLOAD_LEN, max_allowed_packet)) {
        let compressed_len = if compression != Compression::None
            && chunk.len() >= MIN_COMPRESS_LENGTH
            && let Some(deflater) = deflater.as_mut()
        {
            deflater.compress(chunk).map_err(PacketCodecError::Io)?
        } else {
            None
        };

        match compressed_len {
            Some(compressed_len) if compressed_len < chunk.len() => {
                dst.reserve_wiping(7 + compressed_len);
                dst.put_uint_le(compressed_len as u64, 3);
                dst.put_u8(seq_id);
                dst.put_uint_le(chunk.len() as u64, 3);
                dst.put_slice(
                    &deflater.as_ref().expect("deflater present").output()[..compressed_len],
                );
            }
            _ => {
                dst.reserve_wiping(7 + chunk.len());
                dst.put_uint_le(chunk.len() as u64, 3);
                dst.put_u8(seq_id);
                dst.put_uint_le(0, 3);
                dst.put_slice(chunk);
            }
        }

        seq_id = seq_id.wrapping_add(1);
    }

    src.clear_wiping();

    Ok(seq_id)
}

/// Stores information about compressed packet being decoded.
#[cfg_attr(
    docsrs,
    doc(cfg(any(feature = "compression-zlib", feature = "compression-zstd")))
)]
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum CompData {
    /// Compressed(&lt;needed&gt;, &lt;uncompressed len&gt;)
    Compressed(NonZeroUsize, NonZeroUsize),
    /// Uncompressed(&lt;needed&gt;)
    Uncompressed(NonZeroUsize),
}

impl CompData {
    /// Creates new `CompData` if given arguments are valid.
    fn new(
        compressed_len: usize,
        uncompressed_len: usize,
        max_allowed_packet: usize,
    ) -> Result<Option<Self>, PacketCodecError> {
        // max_allowed_packet will be an upper boundary
        if max(compressed_len, uncompressed_len) > max_allowed_packet {
            return Err(PacketCodecError::PacketTooLarge);
        }

        let compressed_len = NonZeroUsize::new(compressed_len);
        let uncompressed_len = NonZeroUsize::new(uncompressed_len);

        match (compressed_len, uncompressed_len) {
            (Some(needed), Some(plain_len)) => Ok(Some(CompData::Compressed(needed, plain_len))),
            (Some(needed), None) => Ok(Some(CompData::Uncompressed(needed))),
            (None, Some(_)) => {
                // Zero bytes of compressed data that stores
                // non-zero bytes of plain data? Absurd.
                Err(PacketCodecError::BadCompressedPacketHeader)
            }
            (None, None) => Ok(None),
        }
    }

    /// Returns number of bytes needed to decode packet.
    fn needed(&self) -> usize {
        match *self {
            CompData::Compressed(needed, _) | CompData::Uncompressed(needed) => needed.get(),
        }
    }

    /// Writes the plain data of `payload` into `dst`, inflating it with `inflater` if compressed.
    fn write_payload(
        self,
        payload: &[u8],
        dst: &mut BytesMut,
        inflater: &mut Option<Inflater>,
        compression: Compression,
    ) -> io::Result<()> {
        match self {
            CompData::Uncompressed(_) => {
                dst.reserve_wiping(payload.len());
                dst.extend_from_slice(payload);
                Ok(())
            }
            CompData::Compressed(_, plain_len) => {
                if inflater.is_none() {
                    *inflater = Some(
                        Inflater::new(compression)
                            .map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))?,
                    );
                }
                let inflater = inflater.as_mut().expect("inflater present");
                inflater.decompress(payload, plain_len.get())?;
                dst.reserve_wiping(plain_len.get());
                dst.put_slice(inflater.output());
                Ok(())
            }
        }
    }
}

/// Decoder for MySql compressed packet.
#[cfg_attr(
    docsrs,
    doc(cfg(any(feature = "compression-zlib", feature = "compression-zstd")))
)]
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum CompDecoder {
    /// Decoder is waiting for compressed packet header.
    Idle,
    /// Decoder is decoding a packet.
    Packet {
        /// Compressed packet sequence id.
        seq_id: u8,
        /// Compressed packet size information.
        needed: CompData,
    },
}

impl CompDecoder {
    /// Will try to decode compressed packet from `src` into `dst`.
    ///
    /// This method assumes the default compression configuration
    /// ([`Compression::default`]). Use [`CompDecoder::decode_with_compression`]
    /// to decode packets compressed with another algorithm.
    ///
    /// If packet is decoded, then `ChunkInfo::Last` is returned.
    pub fn decode(
        &mut self,
        src: &mut BytesMut,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
    ) -> Result<Option<ChunkInfo>, PacketCodecError> {
        let mut inflater = None;
        self.decode_with(
            src,
            dst,
            max_allowed_packet,
            Compression::default(),
            &mut inflater,
        )
    }

    /// Same as [`CompDecoder::decode`], but decodes packets compressed with `compression`.
    pub fn decode_with_compression(
        &mut self,
        src: &mut BytesMut,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
        compression: Compression,
    ) -> Result<Option<ChunkInfo>, PacketCodecError> {
        let mut inflater = None;
        self.decode_with(src, dst, max_allowed_packet, compression, &mut inflater)
    }

    fn decode_with(
        &mut self,
        src: &mut BytesMut,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
        compression: Compression,
        inflater: &mut Option<Inflater>,
    ) -> Result<Option<ChunkInfo>, PacketCodecError> {
        match *self {
            CompDecoder::Idle => {
                if src.len() < 7 {
                    // We need at least 7 bytes to read compressed packet header.
                    Ok(None)
                } else {
                    let compressed_len = LittleEndian::read_u24(&*src) as usize;
                    let seq_id = src[3];
                    let uncompressed_len = LittleEndian::read_u24(&src[4..]) as usize;

                    match CompData::new(compressed_len, uncompressed_len, max_allowed_packet)? {
                        Some(needed) => {
                            *self = CompDecoder::Packet { seq_id, needed };
                            self.decode_with(src, dst, max_allowed_packet, compression, inflater)
                        }
                        None => {
                            src.advance_wiping(7);
                            Ok(Some(ChunkInfo::Last(seq_id)))
                        }
                    }
                }
            }
            CompDecoder::Packet { seq_id, needed } => {
                if src.len() >= 7 + needed.needed() {
                    src.advance_wiping(7);
                    needed
                        .write_payload(&src[..needed.needed()], dst, inflater, compression)
                        .map_err(PacketCodecError::Io)?;
                    src.advance_wiping(needed.needed());
                    *self = CompDecoder::Idle;
                    Ok(Some(ChunkInfo::Last(seq_id)))
                } else {
                    Ok(None)
                }
            }
        }
    }
}

/// Compression codec buffers (`in_buf`, `out_buf`) grow to accommodate large packets
/// but never shrink back, effectively leaking memory for the lifetime of the connection.
/// With 20+ compressed connections this can waste 200-500 MB of RSS.
/// We reclaim buffers that have grown past this threshold once they are fully drained.
const COMP_CODEC_SHRINK_THRESHOLD: usize = 4 * 1024 * 1024;

/// Codec for compressed MySql protocol.
#[derive(Debug)]
pub(super) struct CompPacketCodec {
    /// Compression configuration for this codec.
    compression: Compression,
    /// Compressed packet sequence id.
    comp_seq_id: u8,
    /// Buffer for decompressed input data.
    pub(super) in_buf: BytesMut,
    /// Buffer for compressed output data.
    pub(super) out_buf: BytesMut,
    /// Compressed packet decoder.
    comp_decoder: CompDecoder,
    /// Deflate state for outgoing packets.
    deflater: Option<Deflater>,
    /// Inflate state for incoming packets.
    inflater: Option<Inflater>,
    /// Wrapped codec for plain MySql protocol.
    plain_codec: PlainPacketCodec,
}

impl std::fmt::Debug for Deflater {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            #[cfg(feature = "compression-zlib")]
            Self::Zlib(_) => f.write_str("Zlib"),
            #[cfg(feature = "compression-zstd")]
            Self::Zstd(_) => f.write_str("Zstd"),
        }
    }
}

impl std::fmt::Debug for Inflater {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            #[cfg(feature = "compression-zlib")]
            Self::Zlib(_) => f.write_str("Zlib"),
            #[cfg(feature = "compression-zstd")]
            Self::Zstd(_) => f.write_str("Zstd"),
        }
    }
}

#[cfg(feature = "zeroize")]
impl Drop for CompPacketCodec {
    fn drop(&mut self) {
        self.in_buf.clear_wiping();
        self.out_buf.clear_wiping();
    }
}

impl CompPacketCodec {
    /// Creates a new codec that turns the given plain codec into a compressed one.
    pub(super) fn new(
        compression: Compression,
        plain_codec: PlainPacketCodec,
    ) -> Result<Self, PacketCodecError> {
        let mut codec = Self {
            compression,
            comp_seq_id: 0,
            in_buf: BytesMut::with_capacity(DEFAULT_MAX_ALLOWED_PACKET),
            out_buf: BytesMut::with_capacity(DEFAULT_MAX_ALLOWED_PACKET),
            comp_decoder: CompDecoder::Idle,
            deflater: None,
            inflater: None,
            plain_codec,
        };
        codec.set_compression(compression)?;
        Ok(codec)
    }

    /// Updates the compression configuration.
    pub(super) fn set_compression(
        &mut self,
        compression: Compression,
    ) -> Result<(), PacketCodecError> {
        compression.validate()?;
        let deflater = match compression.algorithm() {
            Some(_) => Some(Deflater::new(compression)?),
            None => None,
        };
        // `Compression::None` still needs an inflater for compressed replies.
        let inflater = Some(Inflater::new(compression)?);
        self.compression = compression;
        self.deflater = deflater;
        self.inflater = inflater;
        Ok(())
    }

    /// Sets sequence id to `0`.
    pub(super) fn reset_seq_id(&mut self) {
        self.comp_seq_id = 0;
        self.plain_codec.reset_seq_id();
    }

    /// Overwrites plain sequence id with compressed sequence id
    /// if on compressed packet boundary.
    pub(super) fn sync_seq_id(&mut self) {
        if self.in_buf.is_empty() {
            self.plain_codec.seq_id = self.comp_seq_id;
        }
    }

    /// Will try to decode packet from `src` into `dst`.
    ///
    /// If `true` is returned then `dst` contains full packet.
    pub(super) fn decode<T>(
        &mut self,
        src: &mut BytesMut,
        dst: &mut T,
        max_allowed_packet: usize,
    ) -> Result<bool, PacketCodecError>
    where
        T: AsRef<[u8]>,
        T: BufMut,
    {
        if !self.in_buf.is_empty()
            && self.plain_codec.decode(
                &mut self.in_buf,
                dst,
                max_allowed_packet,
                // the server could sync the sequence id of the plain packet
                // with the id of the last compressed packet
                Some(self.comp_seq_id.wrapping_sub(1)),
            )?
        {
            // After decoding, in_buf may be empty but still hold capacity
            // from previous large responses. Reclaim if over threshold.
            if self.in_buf.is_empty() && self.in_buf.capacity() > COMP_CODEC_SHRINK_THRESHOLD {
                self.in_buf.clear_wiping();
                self.in_buf = BytesMut::new();
            }
            return Ok(true);
        }

        match self.comp_decoder.decode_with(
            src,
            &mut self.in_buf,
            max_allowed_packet,
            self.compression,
            &mut self.inflater,
        )? {
            Some(chunk_info) => {
                if self.comp_seq_id != chunk_info.seq_id() {
                    return Err(PacketCodecError::PacketsOutOfSync);
                }

                self.comp_seq_id = self.comp_seq_id.wrapping_add(1);

                self.decode(src, dst, max_allowed_packet)
            }
            None => Ok(false),
        }
    }

    /// Will try to encode packets into `dst`.
    pub(super) fn encode<T: Buf>(
        &mut self,
        packet: &mut T,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
    ) -> Result<(), PacketCodecError> {
        let result = self
            .plain_codec
            .encode(packet, &mut self.out_buf, max_allowed_packet)
            .and_then(|()| {
                compress_with(
                    self.comp_seq_id,
                    self.compression,
                    &mut self.deflater,
                    max_allowed_packet,
                    &mut self.out_buf,
                    dst,
                )
            });
        if cfg!(feature = "zeroize") && result.is_err() {
            self.out_buf.clear_wiping();
        }
        self.comp_seq_id = result?;

        // compress() drains out_buf but leaves allocated capacity behind.
        // Reclaim if over threshold to avoid holding megabytes idle.
        if self.out_buf.capacity() > COMP_CODEC_SHRINK_THRESHOLD {
            self.out_buf.clear_wiping();
            self.out_buf = BytesMut::new();
        }

        /* Sync packet number if using compression (see net_serv.cc) */
        self.plain_codec.seq_id = self.comp_seq_id;

        Ok(())
    }
}
#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(feature = "compression-zlib")]
    use byteorder::{ByteOrder, LittleEndian};
    #[cfg(feature = "compression-zlib")]
    use flate2::{Compress, FlushCompress};

    use crate::proto::codec::PacketCodec;

    #[cfg(feature = "compression-zlib")]
    const COMPRESSED: &[u8] = &[
        0x22, 0x00, 0x00, 0x00, 0x32, 0x00, 0x00, 0x78, 0x9c, 0xd3, 0x63, 0x60, 0x60, 0x60, 0x2e,
        0x4e, 0xcd, 0x49, 0x4d, 0x2e, 0x51, 0x50, 0x32, 0x30, 0x34, 0x32, 0x36, 0x31, 0x35, 0x33,
        0xb7, 0xb0, 0xc4, 0xcd, 0x52, 0x02, 0x00, 0x0c, 0xd1, 0x0a, 0x6c,
    ];

    const PLAIN: [u8; 46] = [
        0x03, 0x73, 0x65, 0x6c, 0x65, 0x63, 0x74, 0x20, 0x22, 0x30, 0x31, 0x32, 0x33, 0x34, 0x35,
        0x36, 0x37, 0x38, 0x39, 0x30, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x30,
        0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x30, 0x31, 0x32, 0x33, 0x34, 0x35,
        0x22,
    ];

    #[test]
    #[cfg(feature = "compression-zlib")]
    fn compressed_roundtrip() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        let mut src = BytesMut::from(COMPRESSED);

        encoder.compress(Compression::best()).unwrap();
        decoder.compress(Compression::best()).unwrap();

        let mut dst = vec![];
        let result = decoder.decode(&mut src, &mut dst).unwrap();
        assert!(result);
        assert_eq!(&*dst, PLAIN);
        encoder.encode(&mut &*dst, &mut src).unwrap();

        let mut dst = vec![];
        decoder.reset_seq_id();
        let result = decoder.decode(&mut src, &mut dst).unwrap();
        assert!(result);
        assert_eq!(&*dst, PLAIN);
    }

    #[test]
    fn compression_none() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        let mut src = BytesMut::new();

        encoder.compress(Compression::none()).unwrap();
        decoder.compress(Compression::none()).unwrap();

        encoder.encode(&mut (&PLAIN[..]), &mut src).unwrap();
        let mut dst = vec![];
        let result = decoder.decode(&mut src, &mut dst).unwrap();
        assert!(result);
        assert_eq!(&*dst, PLAIN);
    }

    #[cfg(feature = "compression-zlib")]
    #[test]
    fn compression_none_decodes_compressed_packets() {
        let mut encoder = PacketCodec {
            max_allowed_packet: 64 * 1024,
            ..Default::default()
        };
        encoder.compress(Compression::zlib(6)).unwrap();
        let packet = payload(4096, 5);
        let mut wire = BytesMut::new();
        encoder.encode(&mut &*packet, &mut wire).unwrap();
        assert_ne!(wire[4] | wire[5] | wire[6], 0, "packet must be compressed");

        let mut decoder = PacketCodec {
            max_allowed_packet: 64 * 1024,
            ..Default::default()
        };
        decoder.compress(Compression::none()).unwrap();
        let mut dst = vec![];
        assert!(decoder.decode(&mut wire, &mut dst).unwrap());
        assert_eq!(dst, packet);
    }

    #[cfg(all(feature = "compression-zstd", not(feature = "compression-zlib")))]
    #[test]
    fn compression_none_decodes_zstd_packets_in_zstd_only_build() {
        let mut encoder = PacketCodec {
            max_allowed_packet: 64 * 1024,
            ..Default::default()
        };
        encoder.compress(Compression::zstd(3)).unwrap();
        let packet = payload(4096, 5);
        let mut wire = BytesMut::new();
        encoder.encode(&mut &*packet, &mut wire).unwrap();
        assert_ne!(wire[4] | wire[5] | wire[6], 0, "packet must be compressed");

        let mut decoder = PacketCodec {
            max_allowed_packet: 64 * 1024,
            ..Default::default()
        };
        decoder.compress(Compression::none()).unwrap();
        let mut dst = vec![];
        assert!(decoder.decode(&mut wire, &mut dst).unwrap());
        assert_eq!(dst, packet);
    }

    fn payload(len: usize, seed: u64) -> Vec<u8> {
        let mut state = seed;
        (0..len)
            .map(|i| {
                if i % 64 < 48 {
                    b"SELECT id, name FROM users WHERE id = 1"[i % 39]
                } else {
                    state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
                    (state >> 56) as u8
                }
            })
            .collect()
    }

    fn incompressible(len: usize) -> Vec<u8> {
        let mut state = 0x9e3779b97f4a7c15u64;
        (0..len)
            .map(|_| {
                state ^= state << 13;
                state ^= state >> 7;
                state ^= state << 17;
                state as u8
            })
            .collect()
    }

    #[cfg(feature = "compression-zlib")]
    fn deflates_to_its_own_length(len: usize) -> Vec<u8> {
        (0..len)
            .map(|text_len| {
                let mut packet: Vec<u8> = b"SELECT id, name FROM users WHERE id = 1"
                    .iter()
                    .cycle()
                    .take(text_len)
                    .copied()
                    .collect();
                packet.extend(incompressible(len - text_len));
                packet
            })
            .find(|packet| {
                let mut deflated = Vec::with_capacity(len + 64);
                Compress::new(flate2::Compression::default(), true)
                    .compress_vec(packet, &mut deflated, FlushCompress::Finish)
                    .unwrap();
                deflated.len() == len
            })
            .unwrap()
    }

    #[cfg(feature = "compression-zlib")]
    fn compressed_packet(seq_id: u8, plain_len: usize, plain: &[u8]) -> BytesMut {
        let mut deflater = Compress::new(flate2::Compression::default(), true);
        let mut deflated = Vec::with_capacity(plain.len() + 64);
        deflater
            .compress_vec(plain, &mut deflated, FlushCompress::Finish)
            .unwrap();
        let mut packet = BytesMut::new();
        packet.put_uint_le(deflated.len() as u64, 3);
        packet.put_u8(seq_id);
        packet.put_uint_le(plain_len as u64, 3);
        packet.put_slice(&deflated);
        packet
    }

    #[test]
    #[cfg(feature = "compression-zlib")]
    fn compressed_roundtrip_reuses_streams() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        encoder.max_allowed_packet = 64 * 1024 * 1024;
        decoder.max_allowed_packet = 64 * 1024 * 1024;
        encoder.compress(Compression::default()).unwrap();
        decoder.compress(Compression::default()).unwrap();

        let lengths = [
            0,
            1,
            MIN_COMPRESS_LENGTH - 5,
            MIN_COMPRESS_LENGTH - 4,
            MIN_COMPRESS_LENGTH,
            4096,
            100_000,
            MAX_PAYLOAD_LEN - 4,
            MAX_PAYLOAD_LEN + 100,
        ];
        for (i, len) in lengths.into_iter().enumerate() {
            if i == 4 {
                encoder.compress(Compression::fast()).unwrap();
            }
            for packet in [payload(len, i as u64), incompressible(len)] {
                let mut wire = BytesMut::new();
                encoder.reset_seq_id();
                encoder.encode(&mut &*packet, &mut wire).unwrap();
                let mut dst = vec![];
                decoder.reset_seq_id();
                assert!(decoder.decode(&mut wire, &mut dst).unwrap(), "{len}");
                assert_eq!(dst, packet, "{len}");
                assert!(wire.is_empty());
            }
        }
    }

    #[test]
    #[cfg(feature = "compression-zlib")]
    fn small_and_incompressible_packets_are_sent_uncompressed() {
        for packet in [
            payload(MIN_COMPRESS_LENGTH - 5, 1),
            incompressible(MIN_COMPRESS_LENGTH * 4),
            deflates_to_its_own_length(MIN_COMPRESS_LENGTH * 2),
        ] {
            let mut src = BytesMut::from(&packet[..]);
            let mut wire = BytesMut::new();
            compress(
                0,
                Compression::default(),
                DEFAULT_MAX_ALLOWED_PACKET,
                &mut src,
                &mut wire,
            )
            .unwrap();
            assert_eq!(LittleEndian::read_u24(&wire[4..]), 0);
            assert_eq!(&wire[7..], &packet[..]);
        }

        let packet = payload(MIN_COMPRESS_LENGTH, 2);
        let mut src = BytesMut::from(&packet[..]);
        let mut wire = BytesMut::new();
        compress(
            0,
            Compression::default(),
            DEFAULT_MAX_ALLOWED_PACKET,
            &mut src,
            &mut wire,
        )
        .unwrap();
        assert_eq!(LittleEndian::read_u24(&wire[4..]) as usize, packet.len());
        assert!(wire.len() < packet.len());
    }

    #[test]
    #[cfg(feature = "compression-zlib")]
    fn changing_compression_level_takes_effect() {
        let packet = payload(4096, 4);
        let mut codec = PacketCodec::default();
        codec.compress(Compression::none()).unwrap();
        codec.compress(Compression::default()).unwrap();
        let mut wire = BytesMut::new();
        codec.encode(&mut &*packet, &mut wire).unwrap();
        assert_eq!(
            LittleEndian::read_u24(&wire[4..]) as usize,
            packet.len() + 4
        );
        assert!(wire.len() < packet.len());
    }

    #[test]
    #[cfg(feature = "compression-zlib")]
    fn rejects_packet_that_inflates_to_another_length() {
        let mut plain = BytesMut::new();
        plain.put_uint_le(1000, 3);
        plain.put_u8(0);
        plain.put_slice(&payload(1000, 3));

        for declared in [plain.len() + 1, plain.len() - 1] {
            let mut decoder = PacketCodec::default();
            decoder.compress(Compression::default()).unwrap();
            let mut src = compressed_packet(0, declared, &plain);
            let mut dst = vec![];
            assert!(decoder.decode(&mut src, &mut dst).is_err(), "{declared}");
        }

        let mut decoder = PacketCodec::default();
        decoder.compress(Compression::default()).unwrap();
        let mut src = compressed_packet(0, plain.len(), &plain);
        let mut dst = vec![];
        assert!(decoder.decode(&mut src, &mut dst).unwrap());
        assert_eq!(dst, &plain[4..]);
    }
    #[cfg(feature = "compression-zstd")]
    const ZSTD_COMPRESSED: &[u8] = &[
        0x42, 0x00, 0x00, 0x00, 0x04, 0x04, 0x00, 0x28, 0xb5, 0x2f, 0xfd, 0x04, 0x58, 0xad, 0x01,
        0x00, 0xc4, 0x02, 0x00, 0x04, 0x00, 0x00, 0x53, 0x45, 0x4c, 0x45, 0x43, 0x54, 0x20, 0x69,
        0x64, 0x2c, 0x20, 0x6e, 0x61, 0x6d, 0x65, 0x20, 0x46, 0x52, 0x4f, 0x4d, 0x20, 0x75, 0x73,
        0x65, 0x72, 0x73, 0x20, 0x57, 0x48, 0x45, 0x52, 0x45, 0x20, 0x69, 0x64, 0x20, 0x3d, 0x20,
        0x31, 0x20, 0x01, 0x00, 0xac, 0xbe, 0x2a, 0x55, 0x06, 0xe2, 0x26, 0x3f, 0x61,
    ];

    #[cfg(feature = "compression-zstd")]
    fn zstd_plain() -> Vec<u8> {
        let mut payload = b"SELECT id, name FROM users WHERE id = 1 ".repeat(30);
        payload.truncate(1024);
        payload.resize(1024, b'x');
        payload
    }

    #[cfg(feature = "compression-zstd")]
    #[test]
    fn decodes_zstd_packet_from_server() {
        let mut decoder = PacketCodec::default();
        decoder.compress(Compression::zstd(3)).unwrap();
        let mut src = BytesMut::from(ZSTD_COMPRESSED);
        let mut dst = vec![];

        assert!(decoder.decode(&mut src, &mut dst).unwrap());
        assert_eq!(dst, zstd_plain());
        assert!(src.is_empty());
    }

    #[cfg(feature = "compression-zstd")]
    const ZSTD_SERVER_COMPRESSED: &[u8] = &[
        0x8f, 0x00, 0x00, 0x01, 0xa1, 0x00, 0x00, 0x28, 0xb5, 0x2f, 0xfd, 0x20, 0xa1, 0x35, 0x04,
        0x00, 0x62, 0xc8, 0x1c, 0x23, 0xa0, 0x29, 0x1d, 0xff, 0xff, 0xff, 0xff, 0x59, 0xd5, 0x01,
        0xeb, 0xc8, 0x96, 0x53, 0xbe, 0xc8, 0x7e, 0xb7, 0xdb, 0x2a, 0x13, 0xc6, 0x99, 0x8c, 0x61,
        0xac, 0xa9, 0x99, 0x45, 0x76, 0x47, 0x55, 0x9e, 0x2d, 0x09, 0x04, 0x63, 0xae, 0xc7, 0x7b,
        0x6e, 0x18, 0xa6, 0xf1, 0x0f, 0xd3, 0xc8, 0xda, 0xaa, 0xc7, 0xfa, 0xd5, 0xe1, 0xd4, 0xc5,
        0x8e, 0x90, 0x8f, 0xd0, 0x31, 0x4a, 0xe8, 0x9a, 0x35, 0x52, 0x25, 0x0c, 0x7f, 0x75, 0xbc,
        0xa7, 0xd6, 0xcf, 0xb5, 0xbc, 0x88, 0x51, 0xad, 0x21, 0x0e, 0x2a, 0xc7, 0x87, 0xc9, 0x6d,
        0x46, 0xcc, 0x08, 0xc5, 0xc2, 0x6f, 0x1a, 0x39, 0x97, 0xaf, 0x3f, 0x3a, 0xcf, 0x08, 0x9d,
        0x72, 0x53, 0x46, 0x4a, 0xa9, 0x60, 0x10, 0x04, 0x06, 0x15, 0xc0, 0xb2, 0x50, 0x02, 0x05,
        0x00, 0x55, 0x03, 0xc0, 0x22, 0x75, 0x20, 0xb4, 0xb5, 0x95, 0xc0, 0x2b, 0x0f, 0xea, 0x0c,
    ];

    #[cfg(feature = "compression-zstd")]
    const ZSTD_SERVER_PLAIN: &[u8] = &[
        0x9d, 0x00, 0x00, 0x01, 0xff, 0x28, 0x04, 0x23, 0x34, 0x32, 0x30, 0x30, 0x30, 0x59, 0x6f,
        0x75, 0x20, 0x68, 0x61, 0x76, 0x65, 0x20, 0x61, 0x6e, 0x20, 0x65, 0x72, 0x72, 0x6f, 0x72,
        0x20, 0x69, 0x6e, 0x20, 0x79, 0x6f, 0x75, 0x72, 0x20, 0x53, 0x51, 0x4c, 0x20, 0x73, 0x79,
        0x6e, 0x74, 0x61, 0x78, 0x3b, 0x20, 0x63, 0x68, 0x65, 0x63, 0x6b, 0x20, 0x74, 0x68, 0x65,
        0x20, 0x6d, 0x61, 0x6e, 0x75, 0x61, 0x6c, 0x20, 0x74, 0x68, 0x61, 0x74, 0x20, 0x63, 0x6f,
        0x72, 0x72, 0x65, 0x73, 0x70, 0x6f, 0x6e, 0x64, 0x73, 0x20, 0x74, 0x6f, 0x20, 0x79, 0x6f,
        0x75, 0x72, 0x20, 0x4d, 0x79, 0x53, 0x51, 0x4c, 0x20, 0x73, 0x65, 0x72, 0x76, 0x65, 0x72,
        0x20, 0x76, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x20, 0x66, 0x6f, 0x72, 0x20, 0x74, 0x68,
        0x65, 0x20, 0x72, 0x69, 0x67, 0x68, 0x74, 0x20, 0x73, 0x79, 0x6e, 0x74, 0x61, 0x78, 0x20,
        0x74, 0x6f, 0x20, 0x75, 0x73, 0x65, 0x20, 0x6e, 0x65, 0x61, 0x72, 0x20, 0x27, 0x24, 0x24,
        0x27, 0x20, 0x61, 0x74, 0x20, 0x6c, 0x69, 0x6e, 0x65, 0x20, 0x31,
    ];

    #[cfg(feature = "compression-zstd")]
    #[test]
    fn decodes_zstd_packet_captured_from_mysql_server() {
        let mut decoder = CompDecoder::Idle;
        let mut src = BytesMut::from(ZSTD_SERVER_COMPRESSED);
        let mut dst = BytesMut::new();

        assert_eq!(
            decoder
                .decode_with_compression(&mut src, &mut dst, 4096, Compression::zstd(3))
                .unwrap(),
            Some(ChunkInfo::Last(1))
        );
        assert_eq!(&dst[..], ZSTD_SERVER_PLAIN);
        assert!(src.is_empty());
    }

    #[cfg(feature = "compression-zstd")]
    #[test]
    fn zstd_roundtrip() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        encoder.max_allowed_packet = 64 * 1024 * 1024;
        decoder.max_allowed_packet = 64 * 1024 * 1024;
        encoder.compress(Compression::zstd(3)).unwrap();
        decoder.compress(Compression::zstd(3)).unwrap();

        for packet in [payload(4096, 7), incompressible(8192), vec![0; 1024]] {
            let mut wire = BytesMut::new();
            encoder.reset_seq_id();
            encoder.encode(&mut &*packet, &mut wire).unwrap();
            let mut dst = vec![];
            decoder.reset_seq_id();
            assert!(decoder.decode(&mut wire, &mut dst).unwrap());
            assert_eq!(dst, packet);
            assert!(wire.is_empty());
        }
    }
    #[cfg(feature = "compression-zstd")]
    #[test]
    fn zstd_rejects_packet_that_inflates_to_another_length() {
        let mut encoder = PacketCodec::default();
        encoder.compress(Compression::zstd(3)).unwrap();
        let packet = payload(4096, 9);
        let mut wire = BytesMut::new();
        encoder.encode(&mut &*packet, &mut wire).unwrap();

        let declared = u32::from_le_bytes([wire[4], wire[5], wire[6], 0]);
        wire[4..7].copy_from_slice(&(declared + 1).to_le_bytes()[..3]);

        let mut decoder = PacketCodec::default();
        decoder.compress(Compression::zstd(3)).unwrap();
        let mut dst = vec![];
        assert!(decoder.decode(&mut wire, &mut dst).is_err());
    }
    #[cfg(feature = "compression-zlib")]
    #[test]
    fn debug_shows_zlib_backend() {
        let mut codec = PacketCodec::default();
        codec.compress(Compression::zlib(6)).unwrap();
        let debug = format!("{codec:?}");
        assert!(debug.contains("Zlib"), "{debug}");
    }

    #[cfg(feature = "compression-zstd")]
    #[test]
    fn debug_shows_zstd_backend() {
        let mut codec = PacketCodec::default();
        codec.compress(Compression::zstd(3)).unwrap();
        let debug = format!("{codec:?}");
        assert!(debug.contains("Zstd"), "{debug}");
    }
}
