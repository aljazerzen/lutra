//! Native implementations of external functions.

use crate::proto;
use lutra_bin::{boxed::Box, string::String, vec::Vec};

/// Implementation of the external functions of a Lutra module.
///
/// Can be registered into [CallRunner](crate::CallRunner) and into the
/// interpreter. Usually implemented by code generated with `lutra-codegen`
/// function traits.
pub trait ExternalModule {
    /// Path of the module, as seen by the runner (e.g. `tasks`).
    ///
    /// Functions of the module implement external functions with ids
    /// `{path}::{name}`. With an empty path, ids are the function names.
    fn path(&self) -> &str;

    /// Functions of this module.
    fn into_functions(self) -> Vec<ExternalFunction>;
}

/// Implementation of an external function, see [ExternalModule].
pub struct ExternalFunction {
    /// Name of the function within its module.
    pub name: String,

    /// Head sizes of the parameters, in bits.
    /// Used to split a tuple of arguments into individual arguments.
    pub param_head_bits: Vec<u32>,

    /// Receives encoded arguments, one buffer per parameter, and returns the
    /// encoded result.
    ///
    /// Each buffer starts with the head of the argument. Its body follows
    /// somewhere after the head, as referenced by relative pointers.
    ///
    /// Fails with [DECODE_ERROR](crate::error_codes::DECODE_ERROR) when
    /// arguments cannot be decoded and with
    /// [EXECUTION_ERROR](crate::error_codes::EXECUTION_ERROR) when the
    /// function panics.
    #[allow(clippy::type_complexity)]
    pub func: Box<dyn Fn(&[&[u8]]) -> Result<Vec<u8>, proto::Error> + Send + Sync>,
}

/// Error of an external function, which causes a panic.
///
/// Only the message ([core::fmt::Display]) of the error is reported.
/// Failures that callers are expected to handle should be part of the
/// function's return type (e.g. an enum), not an error.
pub type BoxError = Box<dyn core::error::Error + Send + Sync>;

impl ExternalFunction {
    /// Calls the function with input of a `repr:call` program.
    ///
    /// For functions with multiple parameters, the input is a tuple of the
    /// arguments. For a single parameter, the input is the argument itself.
    pub fn call_tuple(&self, input: &[u8]) -> Result<Vec<u8>, proto::Error> {
        match self.param_head_bits.as_slice() {
            [] => (self.func)(&[]),
            [_] => (self.func)(&[input]),
            params => {
                let mut args = Vec::with_capacity(params.len());
                let mut offset_bits: u32 = 0;
                for head_bits in params {
                    let offset = offset_bits.div_ceil(8) as usize;
                    args.push(input.get(offset..).ok_or_else(input_too_short)?);
                    offset_bits += head_bits;
                }
                if (offset_bits.div_ceil(8) as usize) > input.len() {
                    return Err(input_too_short());
                }
                (self.func)(&args)
            }
        }
    }
}

fn input_too_short() -> proto::Error {
    proto::Error::from(lutra_bin::Error::InvalidData)
}
