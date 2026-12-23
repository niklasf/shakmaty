#[cfg(feature = "serde")]
use core::fmt;

use crate::{Role, Square, uci::UciMove};

/// A move encoded as exactly 2 bytes.
///
/// # Packing
///
/// ```
/// use shakmaty::{packed::PackedUciMove, Role, Square, uci::UciMove};
///
/// let m = UciMove::Normal {
///     from: Square::G7,
///     to: Square::G8,
///     promotion: Some(Role::Queen),
/// };
///
/// let packed = PackedUciMove::pack(m);
/// let bytes: [u8; 2] = packed.to_bytes();
/// ```
///
/// # Unpacking
///
/// ```
/// # use shakmaty::{packed::PackedUciMove, Role, Square, uci::UciMove};
/// #
/// # let m = UciMove::Normal {
/// #     from: Square::G7,
/// #     to: Square::G8,
/// #     promotion: Some(Role::Queen),
/// # };
/// #
/// # let packed = PackedUciMove::pack(m);
/// # let bytes = packed.to_bytes();
/// #
/// let packed = PackedUciMove::from_bytes(bytes);
/// assert_eq!(packed.unpack(), m);
/// ```
#[cfg_attr(feature = "bincode", derive(bincode::Encode, bincode::Decode))]
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct PackedUciMove {
    inner: [u8; Self::BYTES],
}

impl PackedUciMove {
    pub const BYTES: usize = 2;

    /// Compactly pack the given move.
    pub fn pack(m: UciMove) -> PackedUciMove {
        let (from, to, role, special) = match m {
            UciMove::Normal {
                from,
                to,
                promotion,
            } => (from, to, promotion, false),
            UciMove::Put { role, to } => (to, to, Some(role), true),
            UciMove::Null => (Square::A1, Square::A1, None, true),
        };
        PackedUciMove {
            inner: (u16::from(from)
                | (u16::from(to) << 6)
                | (role.map_or(0, u16::from) << 12)
                | (u16::from(special) << 15))
                .to_le_bytes(),
        }
    }

    /// Unpack the wrapped bytes.
    pub fn unpack(self) -> UciMove {
        let le = u16::from_le_bytes(self.inner);
        let from = Square::try_from(le & 0x3f).expect("masked");
        let to = Square::try_from((le >> 6) & 0x3f).expect("masked");
        let role = match (le >> 12) & 0x7 {
            1 => Some(Role::Pawn),
            2 => Some(Role::Knight),
            3 => Some(Role::Bishop),
            4 => Some(Role::Rook),
            5 => Some(Role::Queen),
            6 => Some(Role::King),
            _ => None,
        };
        let special = (le >> 15) != 0;
        match (from, to, role, special) {
            (from, to, promotion, false) => UciMove::Normal {
                from,
                to,
                promotion,
            },
            (_, to, Some(role), true) => UciMove::Put { role, to },
            (_, _, None, true) => UciMove::Null,
        }
    }

    /// Wrap a given byte representation.
    #[inline]
    pub fn from_bytes(bytes: [u8; Self::BYTES]) -> PackedUciMove {
        PackedUciMove { inner: bytes }
    }

    /// Unwrap the packed byte representation.
    #[inline]
    pub fn to_bytes(self) -> [u8; Self::BYTES] {
        self.inner
    }
}

impl From<UciMove> for PackedUciMove {
    #[inline]
    fn from(m: UciMove) -> PackedUciMove {
        PackedUciMove::pack(m)
    }
}

impl From<PackedUciMove> for UciMove {
    #[inline]
    fn from(packed: PackedUciMove) -> UciMove {
        packed.unpack()
    }
}

impl From<[u8; Self::BYTES]> for PackedUciMove {
    #[inline]
    fn from(bytes: [u8; Self::BYTES]) -> PackedUciMove {
        PackedUciMove::from_bytes(bytes)
    }
}

impl From<PackedUciMove> for [u8; PackedUciMove::BYTES] {
    #[inline]
    fn from(packed: PackedUciMove) -> [u8; PackedUciMove::BYTES] {
        packed.inner
    }
}

#[cfg(feature = "serde")]
impl serde::Serialize for PackedUciMove {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_u16(u16::from_le_bytes(self.inner))
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for PackedUciMove {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        struct PackedUciMoveVisitor;

        impl serde::de::Visitor<'_> for PackedUciMoveVisitor {
            type Value = PackedUciMove;

            fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
                f.write_str("packed uci move as unsigned integer")
            }

            fn visit_u16<E>(self, value: u16) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                Ok(PackedUciMove::from_bytes(value.to_le_bytes()))
            }
        }

        deserializer.deserialize_u16(PackedUciMoveVisitor)
    }
}

#[cfg(feature = "arbitrary")]
impl arbitrary::Arbitrary<'_> for PackedUciMove {
    fn arbitrary(u: &mut arbitrary::Unstructured<'_>) -> arbitrary::Result<Self> {
        Ok(PackedUciMove::pack(UciMove::arbitrary(u)?))
    }

    fn arbitrary_take_rest(u: arbitrary::Unstructured<'_>) -> arbitrary::Result<Self> {
        Ok(PackedUciMove::pack(UciMove::arbitrary_take_rest(u)?))
    }

    fn size_hint(depth: usize) -> (usize, Option<usize>) {
        UciMove::size_hint(depth)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_read_write_uci_move() {
        // Normal (no promotion)
        for from in Square::ALL {
            for to in Square::ALL {
                let uci = UciMove::Normal {
                    from,
                    to,
                    promotion: None,
                };
                assert_eq!(PackedUciMove::pack(uci).unpack(), uci);
            }
        }

        // Normal (promotion)
        for from in Square::ALL {
            for to in Square::ALL {
                for role in Role::ALL {
                    let uci = UciMove::Normal {
                        from,
                        to,
                        promotion: Some(role),
                    };
                    assert_eq!(PackedUciMove::pack(uci).unpack(), uci);
                }
            }
        }

        // Put
        for role in Role::ALL {
            for to in Square::ALL {
                let uci = UciMove::Put { role, to };
                assert_eq!(PackedUciMove::pack(uci).unpack(), uci);
            }
        }

        // Null
        assert_eq!(PackedUciMove::pack(UciMove::Null).unpack(), UciMove::Null);
    }
}
