// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! zstd backend for the compressed protocol.

use std::io;

use super::{Compressor, Decompressor, clear_scratch};

pub(super) struct ZstdCompressor {
    inner: zstd::bulk::Compressor<'static>,
    output: Vec<u8>,
}

impl ZstdCompressor {
    pub(super) fn new(level: i32) -> io::Result<Self> {
        Ok(Self {
            inner: zstd::bulk::Compressor::new(level)?,
            output: Vec::new(),
        })
    }
}

impl Compressor for ZstdCompressor {
    fn compress(&mut self, input: &[u8]) -> io::Result<Option<usize>> {
        clear_scratch(&mut self.output);
        self.output
            .reserve(zstd::zstd_safe::compress_bound(input.len()));
        let written = self.inner.compress_to_buffer(input, &mut self.output)?;
        debug_assert_eq!(written, self.output.len());
        Ok((written < input.len()).then_some(written))
    }

    fn output(&self) -> &[u8] {
        &self.output
    }
}

impl Drop for ZstdCompressor {
    fn drop(&mut self) {
        #[cfg(feature = "zeroize")]
        zeroize::Zeroize::zeroize(&mut self.output);
    }
}

pub(super) struct ZstdDecompressor {
    inner: zstd::bulk::Decompressor<'static>,
    output: Vec<u8>,
}

impl ZstdDecompressor {
    pub(super) fn new() -> io::Result<Self> {
        Ok(Self {
            inner: zstd::bulk::Decompressor::new()?,
            output: Vec::new(),
        })
    }
}

impl Decompressor for ZstdDecompressor {
    fn decompress(&mut self, input: &[u8], expected_len: usize) -> io::Result<()> {
        let output = self.inner.decompress(input, expected_len)?;
        if output.len() != expected_len {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "compressed packet does not inflate to its declared length",
            ));
        }
        #[cfg(feature = "zeroize")]
        zeroize::Zeroize::zeroize(&mut self.output);
        self.output = output;
        Ok(())
    }

    fn output(&self) -> &[u8] {
        &self.output
    }
}

impl Drop for ZstdDecompressor {
    fn drop(&mut self) {
        #[cfg(feature = "zeroize")]
        zeroize::Zeroize::zeroize(&mut self.output);
    }
}
