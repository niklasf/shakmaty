//! Binary encodings that balance compression and encoding/decoding speed.
//!
//! # Stability
//!
//! All encodings are guaranteed to be stable. Changing encodings is considered
//! a semver breaking change and will be noted in the changelog. But note that
//! in such a case a migration by unpacking with the previous version may be
//! required.

mod moves;
mod setup;
mod uci;

#[cfg(feature = "alloc")]
pub use moves::{PackedMoves, PackedMovesEncoder};
pub use moves::{PackedMovesDecoder, UnpackMovesError};
pub use setup::{PackSetupError, PackedSetup, UnpackSetupError};
pub use uci::PackedUciMove;
