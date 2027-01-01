mod cstr;
pub mod emitter;
pub mod error;
#[cfg(feature = "__internals")]
pub mod internals;
pub mod parser;
mod sys;
pub mod tag;
#[cfg(test)]
mod tests;
mod util;

use self::error::Error;
