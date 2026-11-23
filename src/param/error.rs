// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! Errors of the [`Param`](crate::param::Param) type.

use super::ParamType;

/// Errors of [`Param::as_type`](crate::param::Param::as_type).
#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum ParamError {
    #[error("type {ty:?} is incompatible with value kind {kind}")]
    IncompatibleType { ty: ParamType, kind: &'static str },

    #[error("value is out of range for type {ty:?}")]
    OutOfRange { ty: ParamType },
}
