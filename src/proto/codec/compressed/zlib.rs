// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! zlib backend for the compressed protocol.

use std::io;

use flate2::{Compress, Decompress, FlushCompress, FlushDecompress, Status};

use super::{Compressor, Decompressor, clear_scratch};

pub(super) struct ZlibCompressor {
    inner: Compress,
    output: Vec<u8>,
}

impl ZlibCompressor {
    pub(super) fn new(level: u32) -> Self {
        Self {
            inner: Compress::new(flate2::Compression::new(level), true),
            output: Vec::new(),
        }
    }
}

impl Compressor for ZlibCompressor {
    fn compress(&mut self, input: &[u8]) -> io::Result<Option<usize>> {
        clear_scratch(&mut self.output);
        self.output.reserve(input.len() + input.len() / 16 + 64);
        self.inner.reset();
        let status = self
            .inner
            .compress_vec(input, &mut self.output, FlushCompress::Finish)
            .map_err(io::Error::other)?;
        Ok(
            (status == Status::StreamEnd && self.output.len() < input.len())
                .then_some(self.output.len()),
        )
    }

    fn output(&self) -> &[u8] {
        &self.output
    }
}

impl Drop for ZlibCompressor {
    fn drop(&mut self) {
        #[cfg(feature = "zeroize")]
        zeroize::Zeroize::zeroize(&mut self.output);
    }
}

pub(super) struct ZlibDecompressor {
    inner: Decompress,
    output: Vec<u8>,
}

impl ZlibDecompressor {
    pub(super) fn new() -> Self {
        Self {
            inner: Decompress::new(true),
            output: Vec::new(),
        }
    }
}

impl Decompressor for ZlibDecompressor {
    fn decompress(&mut self, input: &[u8], expected_len: usize) -> io::Result<()> {
        clear_scratch(&mut self.output);
        self.output.reserve(expected_len);
        self.inner.reset(true);
        let status = self
            .inner
            .decompress_vec(input, &mut self.output, FlushDecompress::Finish)
            .map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))?;
        if status != Status::StreamEnd || self.output.len() != expected_len {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "compressed packet does not inflate to its declared length: {:?} {} != {}",
                    status,
                    self.output.len(),
                    expected_len
                ),
            ));
        }
        Ok(())
    }

    fn output(&self) -> &[u8] {
        &self.output
    }
}

impl Drop for ZlibDecompressor {
    fn drop(&mut self) {
        #[cfg(feature = "zeroize")]
        zeroize::Zeroize::zeroize(&mut self.output);
    }
}
