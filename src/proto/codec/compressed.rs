// Copyright (c) 2017 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! Compressed MySql protocol support.
//!
//! This module is only compiled when the `compression` feature is enabled.

pub use flate2::Compression;

use byteorder::{ByteOrder, LittleEndian};
use bytes::{Buf, BufMut, BytesMut};
use flate2::{Compress, Decompress, FlushCompress, FlushDecompress, Status};

use std::{
    cmp::{max, min},
    io,
    num::NonZeroUsize,
};

use super::{BytesMutExt, ChunkInfo, PacketCodecError, PlainPacketCodec};
use crate::constants::{DEFAULT_MAX_ALLOWED_PACKET, MAX_PAYLOAD_LEN, MIN_COMPRESS_LENGTH};

/// Will compress all data from `src` to `dst`.
///
/// Compressed packets will start with given `seq_id`. Resulting sequence id will be returned.
#[cfg_attr(docsrs, doc(cfg(feature = "compression")))]
pub fn compress(
    seq_id: u8,
    compression: Compression,
    max_allowed_packet: usize,
    src: &mut BytesMut,
    dst: &mut BytesMut,
) -> Result<u8, PacketCodecError> {
    compress_with(seq_id, compression, &mut None, max_allowed_packet, src, dst)
}

/// Same as [`compress`], but deflates with `deflater`, creating it on first use.
///
/// `deflater` must have been created with `compression`.
fn compress_with(
    mut seq_id: u8,
    compression: Compression,
    deflater: &mut Option<Compress>,
    max_allowed_packet: usize,
    src: &mut BytesMut,
    dst: &mut BytesMut,
) -> Result<u8, PacketCodecError> {
    if src.is_empty() {
        return Ok(0);
    }

    for chunk in src.chunks(min(MAX_PAYLOAD_LEN, max_allowed_packet)) {
        dst.reserve_wiping(7 + chunk.len());

        let compressed_len =
            if compression != Compression::none() && chunk.len() >= MIN_COMPRESS_LENGTH {
                let deflater = deflater.get_or_insert_with(|| Compress::new(compression, true));
                deflate_into(deflater, chunk, dst)?
            } else {
                None
            };

        match compressed_len {
            Some(compressed_len) => {
                dst.put_uint_le(compressed_len as u64, 3);
                dst.put_u8(seq_id);
                dst.put_uint_le(chunk.len() as u64, 3);
                // SAFETY: `deflate_into` initialized `compressed_len` bytes in
                // the spare capacity that follows the 7-byte header.
                unsafe { dst.advance_mut(compressed_len) };
            }
            None => {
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

/// Deflates `chunk` into the spare capacity of `dst`, leaving room for a compressed packet
/// header, and returns the compressed length.
///
/// Returns `None` if `chunk` does not get smaller, so that it is sent uncompressed.
/// `dst` must have at least `7 + chunk.len()` bytes of spare capacity.
fn deflate_into(
    deflater: &mut Compress,
    chunk: &[u8],
    dst: &mut BytesMut,
) -> io::Result<Option<usize>> {
    deflater.reset();
    let dst_buf = &mut dst.spare_capacity_mut()[7..7 + chunk.len()];
    let status = match deflater.compress_uninit(chunk, dst_buf, FlushCompress::Finish) {
        Ok(status) => status,
        Err(err) => {
            dst.wipe_spare(7 + chunk.len());
            return Err(io::Error::other(err));
        }
    };

    let compressed_len = deflater.total_out() as usize;
    if status == Status::StreamEnd && compressed_len < chunk.len() {
        Ok(Some(compressed_len))
    } else {
        Ok(None)
    }
}

/// Inflates `compressed` into `dst`, failing unless it inflates to exactly `plain_len` bytes.
fn inflate_into(
    inflater: &mut Decompress,
    compressed: &[u8],
    plain_len: usize,
    dst: &mut BytesMut,
) -> io::Result<()> {
    inflater.reset(true);
    dst.reserve_wiping(plain_len);
    let dst_buf = &mut dst.spare_capacity_mut()[..plain_len];
    let status = match inflater.decompress_uninit(compressed, dst_buf, FlushDecompress::Finish) {
        Ok(status) => status,
        Err(err) => {
            // Partial plaintext may have been written to the spare capacity.
            dst.wipe_spare(plain_len);
            return Err(io::Error::new(io::ErrorKind::InvalidData, err));
        }
    };

    if status != Status::StreamEnd || inflater.total_out() != plain_len as u64 {
        dst.wipe_spare(plain_len);
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "compressed packet does not inflate to its declared length",
        ));
    }
    // SAFETY: `decompress_uninit` returned `StreamEnd` and reported exactly
    // `plain_len` initialized bytes of output.
    unsafe { dst.advance_mut(plain_len) };
    Ok(())
}

/// Stores information about compressed packet being decoded.
#[cfg_attr(docsrs, doc(cfg(feature = "compression")))]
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
        inflater: &mut Option<Decompress>,
    ) -> io::Result<()> {
        match self {
            CompData::Uncompressed(_) => {
                dst.reserve_wiping(payload.len());
                dst.extend_from_slice(payload);
                Ok(())
            }
            CompData::Compressed(_, plain_len) => {
                let inflater = inflater.get_or_insert_with(|| Decompress::new(true));
                inflate_into(inflater, payload, plain_len.get(), dst)
            }
        }
    }
}

/// Decoder for MySql compressed packet.
#[cfg_attr(docsrs, doc(cfg(feature = "compression")))]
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
    /// If packet is decoded, then `ChunkInfo::Last` is returned.
    pub fn decode(
        &mut self,
        src: &mut BytesMut,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
    ) -> Result<Option<ChunkInfo>, PacketCodecError> {
        self.decode_with(src, dst, max_allowed_packet, &mut None)
    }

    /// Same as [`CompDecoder::decode`], but inflates with `inflater`, creating it on first use.
    fn decode_with(
        &mut self,
        src: &mut BytesMut,
        dst: &mut BytesMut,
        max_allowed_packet: usize,
        inflater: &mut Option<Decompress>,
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
                            self.decode_with(src, dst, max_allowed_packet, inflater)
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
                    needed.write_payload(&src[..needed.needed()], dst, inflater)?;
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
    /// Compression level for this codec.
    level: Compression,
    /// Compressed packet sequence id.
    comp_seq_id: u8,
    /// Buffer for decompressed input data.
    pub(super) in_buf: BytesMut,
    /// Buffer for compressed output data.
    pub(super) out_buf: BytesMut,
    /// Compressed packet decoder.
    comp_decoder: CompDecoder,
    /// Deflate stream for outgoing packets, kept for the connection's lifetime.
    deflater: Option<Compress>,
    /// Inflate stream for incoming packets, kept for the connection's lifetime.
    inflater: Option<Decompress>,
    /// Wrapped codec for plain MySql protocol.
    plain_codec: PlainPacketCodec,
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
    pub(super) fn new(level: Compression, plain_codec: PlainPacketCodec) -> Self {
        Self {
            level,
            comp_seq_id: 0,
            in_buf: BytesMut::with_capacity(DEFAULT_MAX_ALLOWED_PACKET),
            out_buf: BytesMut::with_capacity(DEFAULT_MAX_ALLOWED_PACKET),
            comp_decoder: CompDecoder::Idle,
            deflater: None,
            inflater: None,
            plain_codec,
        }
    }

    /// Updates the compression level, resetting the deflater if it changes.
    pub(super) fn set_level(&mut self, level: Compression) {
        if self.level != level {
            self.level = level;
            self.deflater = None;
        }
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
                    self.level,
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
    use byteorder::{ByteOrder, LittleEndian};

    use crate::proto::codec::PacketCodec;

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
    fn compressed_roundtrip() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        let mut src = BytesMut::from(COMPRESSED);

        encoder.compress(Compression::best());
        decoder.compress(Compression::best());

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

        encoder.compress(Compression::none());
        decoder.compress(Compression::none());

        encoder.encode(&mut (&PLAIN[..]), &mut src).unwrap();
        let mut dst = vec![];
        let result = decoder.decode(&mut src, &mut dst).unwrap();
        assert!(result);
        assert_eq!(&*dst, PLAIN);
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
                Compress::new(Compression::default(), true)
                    .compress_vec(packet, &mut deflated, FlushCompress::Finish)
                    .unwrap();
                deflated.len() == len
            })
            .unwrap()
    }

    fn compressed_packet(seq_id: u8, plain_len: usize, plain: &[u8]) -> BytesMut {
        let mut deflater = Compress::new(Compression::default(), true);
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
    fn compressed_roundtrip_reuses_streams() {
        let mut encoder = PacketCodec::default();
        let mut decoder = PacketCodec::default();
        encoder.max_allowed_packet = 64 * 1024 * 1024;
        decoder.max_allowed_packet = 64 * 1024 * 1024;
        encoder.compress(Compression::default());
        decoder.compress(Compression::default());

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
                encoder.compress(Compression::fast());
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
    fn changing_compression_level_takes_effect() {
        let packet = payload(4096, 4);
        let mut codec = PacketCodec::default();
        codec.compress(Compression::none());
        codec.compress(Compression::default());
        let mut wire = BytesMut::new();
        codec.encode(&mut &*packet, &mut wire).unwrap();
        assert_eq!(
            LittleEndian::read_u24(&wire[4..]) as usize,
            packet.len() + 4
        );
        assert!(wire.len() < packet.len());
    }

    #[test]
    fn rejects_packet_that_inflates_to_another_length() {
        let mut plain = BytesMut::new();
        plain.put_uint_le(1000, 3);
        plain.put_u8(0);
        plain.put_slice(&payload(1000, 3));

        for declared in [plain.len() + 1, plain.len() - 1] {
            let mut decoder = PacketCodec::default();
            decoder.compress(Compression::default());
            let mut src = compressed_packet(0, declared, &plain);
            let mut dst = vec![];
            assert!(decoder.decode(&mut src, &mut dst).is_err(), "{declared}");
        }

        let mut decoder = PacketCodec::default();
        decoder.compress(Compression::default());
        let mut src = compressed_packet(0, plain.len(), &plain);
        let mut dst = vec![];
        assert!(decoder.decode(&mut src, &mut dst).unwrap());
        assert_eq!(dst, &plain[4..]);
    }
}
