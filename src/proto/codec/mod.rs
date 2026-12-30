// Copyright (c) 2017 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! MySql protocol codec implementation.
//!
//! Support for the compressed protocol is available with the
//! `compression-zlib` and/or `compression-zstd` features.

use byteorder::{ByteOrder, LittleEndian};
use bytes::{Buf, BufMut, BytesMut};

use std::{
    cmp::{max, min},
    num::NonZeroUsize,
};

use self::error::PacketCodecError;
use crate::constants::{DEFAULT_MAX_ALLOWED_PACKET, MAX_PAYLOAD_LEN};

pub mod error;

mod compression;

pub use self::compression::{Compression, CompressionAlgorithm};

#[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
mod compressed;

#[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
/// Will compress all data from `src` to `dst`.
///
/// Without a compression feature this always returns
/// [`PacketCodecError::FeatureRequired`].
pub fn compress(
    _seq_id: u8,
    compression: Compression,
    _max_allowed_packet: usize,
    _src: &mut BytesMut,
    _dst: &mut BytesMut,
) -> Result<u8, PacketCodecError> {
    compression.validate()?;
    Err(PacketCodecError::FeatureRequired(
        "compression-zlib or compression-zstd",
    ))
}

#[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
#[cfg_attr(
    docsrs,
    doc(cfg(any(feature = "compression-zlib", feature = "compression-zstd")))
)]
pub use self::compressed::compress;
#[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
#[cfg_attr(
    docsrs,
    doc(cfg(any(feature = "compression-zlib", feature = "compression-zstd")))
)]
pub use self::compressed::{CompData, CompDecoder};

#[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
use self::compressed::CompPacketCodec;

/// Overwrites `bytes` with zeros if the `zeroize` feature is enabled.
#[inline]
fn wipe(bytes: &mut [u8]) {
    #[cfg(feature = "zeroize")]
    zeroize::Zeroize::zeroize(bytes);
    #[cfg(not(feature = "zeroize"))]
    let _ = bytes;
}

/// [`BytesMut`] operations that wipe the bytes they release when the `zeroize`
/// feature is enabled.
trait BytesMutExt {
    /// Same as [`BytesMut::reserve`].
    ///
    /// If the `zeroize` feature is enabled and the buffer needs to grow, the live
    /// bytes are moved into a new allocation and wiped from the old one, because
    /// [`BytesMut::reserve`] may release or reuse the old allocation without
    /// clearing it.
    fn reserve_wiping(&mut self, additional: usize);

    /// Same as [`BytesMut::clear`], but wipes the bytes first if the `zeroize`
    /// feature is enabled.
    #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
    fn clear_wiping(&mut self);

    /// Same as [`Buf::advance`], but wipes the skipped bytes first if the
    /// `zeroize` feature is enabled.
    fn advance_wiping(&mut self, count: usize);
}

impl BytesMutExt for BytesMut {
    #[inline]
    fn reserve_wiping(&mut self, additional: usize) {
        if cfg!(feature = "zeroize") && additional > self.capacity() - self.len() {
            let required = self
                .len()
                .checked_add(additional)
                .expect("buffer capacity overflow");
            let mut replacement = BytesMut::with_capacity(max(required, self.capacity() * 2));
            replacement.extend_from_slice(self);
            wipe(self);
            *self = replacement;
        } else {
            self.reserve(additional);
        }
    }

    #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
    #[inline]
    fn clear_wiping(&mut self) {
        wipe(self);
        self.clear();
    }

    #[inline]
    fn advance_wiping(&mut self, count: usize) {
        wipe(&mut self[..count]);
        self.advance(count);
    }
}

/// Will split given `packet` to MySql packet chunks and write into `dst`.
///
/// Chunk ids will start with given `seq_id`.
///
/// Resulting sequence id will be returned.
pub fn packet_to_chunks<T: Buf>(mut seq_id: u8, packet: &mut T, dst: &mut BytesMut) -> u8 {
    let extra_packet = packet.remaining().is_multiple_of(MAX_PAYLOAD_LEN);
    dst.reserve_wiping(packet.remaining() + (packet.remaining() / MAX_PAYLOAD_LEN) * 4 + 4);

    while packet.has_remaining() {
        let mut chunk_len = min(packet.remaining(), MAX_PAYLOAD_LEN);
        dst.put_u32_le(chunk_len as u32 | (u32::from(seq_id) << 24));
        while chunk_len > 0 {
            let chunk = packet.chunk();
            let count = min(chunk.len(), chunk_len);
            dst.put(&chunk[..count]);
            chunk_len -= count;
            packet.advance(count);
        }
        seq_id = seq_id.wrapping_add(1);
    }

    if extra_packet {
        dst.put_u32_le(u32::from(seq_id) << 24);
        seq_id = seq_id.wrapping_add(1);
    }

    seq_id
}

/// Chunk info.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum ChunkInfo {
    /// A packet chunk with given sequence id that isn't last in a packet.
    ///
    /// Only makes sense for plain MySql protocol.
    Middle(u8),
    /// Last chunk in a packet. Stores chunk sequence id.
    ///
    /// The only variant that `CompDecoder` will return.
    Last(u8),
}

impl ChunkInfo {
    fn seq_id(self) -> u8 {
        match self {
            ChunkInfo::Middle(x) | ChunkInfo::Last(x) => x,
        }
    }
}

/// Decoder for MySql protocol chunk.
#[derive(Debug, Clone, Copy, Eq, PartialEq, Default)]
pub enum ChunkDecoder {
    /// Decoder is waiting for the first or subsequent packet chunk.
    ///
    /// It'll need at least 4 bytes to start decoding a chunk.
    #[default]
    Idle,
    /// Chunk is being decoded.
    Chunk {
        /// Sequence id of chunk being decoded.
        seq_id: u8,
        /// Number of bytes needed to finish this chunk.
        needed: NonZeroUsize,
    },
}

impl ChunkDecoder {
    /// Will try to decode MySql packet chunk from `src` to `dst`.
    ///
    /// If chunk is decoded, then `ChunkInfo` is returned.
    ///
    /// If the `dst` buffer isn't empty then it is expected that it contains previous chunks
    /// of the same packet, or this function may erroneously report
    /// [`PacketCodecError::PacketTooLarge`] error.
    pub fn decode<T>(
        &mut self,
        src: &mut BytesMut,
        dst: &mut T,
        max_allowed_packet: usize,
    ) -> Result<Option<ChunkInfo>, PacketCodecError>
    where
        T: AsRef<[u8]>,
        T: BufMut,
    {
        match *self {
            ChunkDecoder::Idle => {
                if src.len() < 4 {
                    // We need at least 4 bytes to read chunk length and sequence id.
                    Ok(None)
                } else {
                    let raw_chunk_len = LittleEndian::read_u24(&*src) as usize;
                    let seq_id = src[3];

                    match NonZeroUsize::new(raw_chunk_len) {
                        Some(chunk_len) => {
                            if dst.as_ref().len() + chunk_len.get() > max_allowed_packet {
                                return Err(PacketCodecError::PacketTooLarge);
                            }

                            *self = ChunkDecoder::Chunk {
                                seq_id,
                                needed: chunk_len,
                            };

                            if src.len() > 4 {
                                self.decode(src, dst, max_allowed_packet)
                            } else {
                                Ok(None)
                            }
                        }
                        None => {
                            src.advance_wiping(4);
                            Ok(Some(ChunkInfo::Last(seq_id)))
                        }
                    }
                }
            }
            ChunkDecoder::Chunk { seq_id, needed } => {
                if src.len() >= 4 + needed.get() {
                    src.advance_wiping(4);

                    dst.put_slice(&src[..needed.get()]);
                    src.advance_wiping(needed.get());

                    *self = ChunkDecoder::Idle;

                    if dst.as_ref().len() % MAX_PAYLOAD_LEN == 0 {
                        Ok(Some(ChunkInfo::Middle(seq_id)))
                    } else {
                        Ok(Some(ChunkInfo::Last(seq_id)))
                    }
                } else {
                    Ok(None)
                }
            }
        }
    }
}

/// Codec for MySql protocol packets.
///
/// When a `compression-*` feature is enabled, the codec also supports the
/// compressed protocol (see `PacketCodec::compress`).
///
/// # The `zeroize` feature
///
/// With the `zeroize` feature enabled the codec makes a best-effort attempt to wipe protocol
/// bytes it has finished with. Precisely, it overwrites with zeros:
///
/// * bytes consumed from the `src` buffer passed to [`PacketCodec::decode`], before the buffer
///   advances past them;
/// * the compressed codec's internal staging buffers when they are cleared, when they have to
///   grow (the old allocation is wiped after the live bytes are copied out), and when the
///   codec is dropped;
/// * partial output left in spare capacity by a failed inflate or deflate.
///
/// The following is **not** wiped, so this feature is not a guarantee that no copy of the
/// data remains in memory:
///
/// * the internal state of the zlib/zstd compressor and decompressor (including the zlib
///   sliding window and the zstd history), which those libraries do not expose for wiping;
/// * the output buffers owned by the caller: the decoded packet in the `dst` passed to
///   [`PacketCodec::decode`] (including earlier allocations it releases when it grows,
///   whether it is a `BytesMut` or a `Vec<u8>`), and the encoded bytes in the `dst` passed to
///   [`PacketCodec::encode`] (when the codec itself has to grow that `dst`, the old
///   allocation is wiped);
/// * the packet passed to [`PacketCodec::encode`], and anything outside the codec such as
///   socket buffers, the kernel, or copies made by the caller;
/// * the plain (uncompressed) codec, which keeps no buffers of its own beyond `src`/`dst`.
///
/// Without the feature, behaviour is unchanged.
#[derive(Debug)]
pub struct PacketCodec {
    /// Maximum size of a packet for this codec.
    pub max_allowed_packet: usize,
    /// Actual implementation.
    inner: PacketCodecInner,
}

impl PacketCodec {
    /// Sets sequence id to `0`.
    pub fn reset_seq_id(&mut self) {
        self.inner.reset_seq_id();
    }

    /// Overwrites plain sequence id with compressed sequence id.
    pub fn sync_seq_id(&mut self) {
        self.inner.sync_seq_id();
    }

    /// Turns compression on.
    ///
    /// Returns [`PacketCodecError::FeatureRequired`] if the selected algorithm
    /// is not available, and [`PacketCodecError::InvalidCompressionLevel`] if
    /// the level is out of range. On error the codec state is left unchanged.
    ///
    /// The value must match the algorithm negotiated for the connection (see
    /// [`HandshakeResponse::with_compression`](crate::packets::HandshakeResponse::with_compression)).
    pub fn compress(&mut self, compression: Compression) -> Result<(), PacketCodecError> {
        compression.validate()?;
        #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
        {
            self.inner.compress(compression)
        }
        #[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
        {
            let _ = compression;
            Err(PacketCodecError::FeatureRequired(
                "compression-zlib or compression-zstd",
            ))
        }
    }

    /// Will try to decode a packet from `src` into `dst`.
    ///
    /// Returns
    ///
    /// * `true` - decoded packet was written into the `dst`,
    /// * `false` - `src` did not contain a full packet.
    pub fn decode<T>(&mut self, src: &mut BytesMut, dst: &mut T) -> Result<bool, PacketCodecError>
    where
        T: AsRef<[u8]>,
        T: BufMut,
    {
        self.inner.decode(src, dst, self.max_allowed_packet)
    }

    /// Will encode packets into `dst`.
    pub fn encode<T: Buf>(
        &mut self,
        src: &mut T,
        dst: &mut BytesMut,
    ) -> Result<(), PacketCodecError> {
        self.inner.encode(src, dst, self.max_allowed_packet)
    }
}

impl Default for PacketCodec {
    fn default() -> Self {
        Self {
            max_allowed_packet: DEFAULT_MAX_ALLOWED_PACKET,
            inner: Default::default(),
        }
    }
}

/// Packet codec implementation.
#[derive(Debug)]
enum PacketCodecInner {
    /// Plain packet codec.
    Plain(PlainPacketCodec),
    /// Compressed packet codec.
    #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
    Comp(CompPacketCodec),
}

impl PacketCodecInner {
    /// Sets sequence id to `0`.
    fn reset_seq_id(&mut self) {
        match self {
            PacketCodecInner::Plain(c) => c.reset_seq_id(),
            #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
            PacketCodecInner::Comp(c) => c.reset_seq_id(),
        }
    }

    /// Overwrites plain sequence id with compressed sequence id.
    fn sync_seq_id(&mut self) {
        match self {
            PacketCodecInner::Plain(_) => (),
            #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
            PacketCodecInner::Comp(c) => c.sync_seq_id(),
        }
    }

    /// Turns compression on.
    #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
    fn compress(&mut self, compression: Compression) -> Result<(), PacketCodecError> {
        match self {
            PacketCodecInner::Plain(c) => {
                // Build the compressed codec before replacing `self`, so a
                // failed `compress` (e.g. `FeatureRequired`) leaves the plain
                // codec's sequence id and decoder state intact.
                let compressed = CompPacketCodec::new(compression, c.clone())?;
                *self = PacketCodecInner::Comp(compressed);
            }
            PacketCodecInner::Comp(c) => c.set_compression(compression)?,
        }
        Ok(())
    }

    /// Will try to decode packet from `src` into `dst`.
    ///
    /// If `true` is returned then `dst` contains full packet.
    fn decode<T>(
        &mut self,
        src: &mut BytesMut,
        dst: &mut T,
        max_allowed_packet: usize,
    ) -> Result<bool, PacketCodecError>
    where
        T: AsRef<[u8]>,
        T: BufMut,
    {
        match self {
            PacketCodecInner::Plain(codec) => codec.decode(src, dst, max_allowed_packet, None),
            #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
            PacketCodecInner::Comp(codec) => codec.decode(src, dst, max_allowed_packet),
        }
    }

    /// Will try to encode packets into `dst`.
    fn encode<T: Buf>(
        &mut self,
        packet: &mut T,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
    ) -> Result<(), PacketCodecError> {
        match self {
            PacketCodecInner::Plain(codec) => codec.encode(packet, dst, max_allowed_packet),
            #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
            PacketCodecInner::Comp(codec) => codec.encode(packet, dst, max_allowed_packet),
        }
    }
}

impl Default for PacketCodecInner {
    fn default() -> Self {
        PacketCodecInner::Plain(Default::default())
    }
}

/// Codec for plain MySql protocol.
#[derive(Debug, Clone, Eq, PartialEq, Default)]
struct PlainPacketCodec {
    /// Chunk sequence id.
    pub seq_id: u8,
    /// Chunk decoder.
    chunk_decoder: ChunkDecoder,
}

impl PlainPacketCodec {
    /// Sets sequence id to `0`.
    fn reset_seq_id(&mut self) {
        self.seq_id = 0;
    }

    /// Will try to decode packet from `src` into `dst`.
    ///
    /// * `comp_seq_id` - is the sequence id of the last compressed packet (if any).
    ///
    /// If `true` is returned then `dst` contains full packet.
    fn decode<T>(
        &mut self,
        src: &mut BytesMut,
        dst: &mut T,
        max_allowed_packet: usize,
        comp_seq_id: Option<u8>,
    ) -> Result<bool, PacketCodecError>
    where
        T: AsRef<[u8]>,
        T: BufMut,
    {
        match self.chunk_decoder.decode(src, dst, max_allowed_packet)? {
            Some(chunk_info) => {
                if self.seq_id != chunk_info.seq_id() {
                    match comp_seq_id {
                        Some(seq_id) if seq_id == chunk_info.seq_id() => {
                            // server synchronized pkt_nr (in `net_flush`)
                            self.seq_id = seq_id;
                        }
                        _ => {
                            return Err(PacketCodecError::PacketsOutOfSync);
                        }
                    }
                }

                self.seq_id = self.seq_id.wrapping_add(1);

                match chunk_info {
                    ChunkInfo::Middle(_) => {
                        if !src.is_empty() {
                            self.decode(src, dst, max_allowed_packet, comp_seq_id)
                        } else {
                            Ok(false)
                        }
                    }
                    ChunkInfo::Last(_) => Ok(true),
                }
            }
            None => Ok(false),
        }
    }

    /// Will try to encode packets into `dst`.
    fn encode<T: Buf>(
        &mut self,
        packet: &mut T,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
    ) -> Result<(), PacketCodecError> {
        if packet.remaining() > max_allowed_packet {
            return Err(PacketCodecError::PacketTooLarge);
        }

        self.seq_id = packet_to_chunks(self.seq_id, packet, dst);

        Ok(())
    }
}

#[cfg(all(test, feature = "zeroize"))]
mod zeroize_tests;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn zero_len_packet() -> Result<(), error::PacketCodecError> {
        let mut encoder = PacketCodec::default();
        let mut empty: &[u8] = &[];
        let mut src = BytesMut::new();
        encoder.encode(&mut empty, &mut src)?;

        let mut dst = vec![];
        let mut decoder = PacketCodec::default();
        let result = decoder.decode(&mut src, &mut dst)?;
        assert!(result);
        assert_eq!(dst, vec![0_u8; 0]);

        Ok(())
    }

    #[test]
    fn regular_packet() -> Result<(), error::PacketCodecError> {
        let mut encoder = PacketCodec::default();
        let mut src = BytesMut::new();
        encoder.encode(&mut &[0x31_u8, 0x32, 0x33][..], &mut src)?;

        let mut dst = vec![];
        let mut decoder = PacketCodec::default();
        let result = decoder.decode(&mut src, &mut dst)?;
        assert!(result);
        assert_eq!(dst, vec![0x31, 0x32, 0x33]);

        Ok(())
    }

    #[test]
    fn packet_sequence() -> Result<(), error::PacketCodecError> {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        let mut src = BytesMut::new();

        for i in 0..1024_usize {
            encoder.encode(&mut &*vec![0; i], &mut src)?;
            let mut dst = vec![];
            let result = decoder.decode(&mut src, &mut dst)?;
            assert!(result);
            assert_eq!(dst, vec![0; i]);
        }

        Ok(())
    }

    #[test]
    fn large_packets() -> Result<(), error::PacketCodecError> {
        let lengths = vec![MAX_PAYLOAD_LEN, MAX_PAYLOAD_LEN + 1, MAX_PAYLOAD_LEN * 2];
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        let mut src = BytesMut::new();

        decoder.max_allowed_packet = *lengths.iter().max().unwrap();
        encoder.max_allowed_packet = *lengths.iter().max().unwrap();

        for &len in &lengths {
            encoder.encode(&mut &*vec![0x42_u8; len], &mut src)?;
        }

        for &len in &lengths {
            let mut dst = vec![];
            let result = decoder.decode(&mut src, &mut dst)?;
            assert!(result);
            assert_eq!(dst, vec![0x42; len]);
        }

        Ok(())
    }

    #[test]
    #[should_panic(expected = "PacketsOutOfSync")]
    fn out_of_sync() {
        let mut src = BytesMut::from(&b"\x00\x00\x00\x01"[..]);
        let mut codec = PacketCodec::default();
        let mut dst = vec![];
        codec.decode(&mut src, &mut dst).unwrap();
    }

    #[test]
    #[should_panic(expected = "PacketTooLarge")]
    fn packet_too_large() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        let mut src = BytesMut::new();

        encoder
            .encode(&mut &*vec![0; encoder.max_allowed_packet + 1], &mut src)
            .unwrap();
        let mut dst = vec![];
        decoder.decode(&mut src, &mut dst).unwrap();
    }
    #[cfg(any(feature = "compression-zlib", feature = "compression-zstd"))]
    #[test]
    fn rejects_invalid_compression_levels() {
        let mut codec = PacketCodec::default();
        assert!(matches!(
            codec.compress(Compression::Zlib(10)),
            Err(PacketCodecError::InvalidCompressionLevel)
        ));
        assert!(matches!(
            codec.compress(Compression::Zstd(0)),
            Err(PacketCodecError::InvalidCompressionLevel)
        ));
        assert!(matches!(
            codec.compress(Compression::Zstd(23)),
            Err(PacketCodecError::InvalidCompressionLevel)
        ));
    }

    #[cfg(not(any(feature = "compression-zlib", feature = "compression-zstd")))]
    #[test]
    fn compression_requires_a_feature() {
        let mut codec = PacketCodec::default();
        assert!(matches!(
            codec.compress(Compression::Zlib(6)),
            Err(PacketCodecError::FeatureRequired(_))
        ));
        assert!(matches!(
            codec.compress(Compression::Zstd(3)),
            Err(PacketCodecError::FeatureRequired(_))
        ));
    }
    #[cfg(all(feature = "compression-zlib", not(feature = "compression-zstd")))]
    #[test]
    fn failed_compress_preserves_plain_codec_state() {
        let mut codec = PacketCodec::default();
        let mut wire = BytesMut::new();

        codec.encode(&mut &b"hello"[..], &mut wire).unwrap();
        assert_eq!(wire[3], 0, "first packet must have sequence id 0");

        assert!(matches!(
            codec.compress(Compression::Zstd(3)),
            Err(PacketCodecError::FeatureRequired("compression-zstd"))
        ));

        wire.clear();
        codec.encode(&mut &b"hello"[..], &mut wire).unwrap();
        assert_eq!(
            wire[3], 1,
            "sequence id must survive a failed compression switch"
        );
    }
}
