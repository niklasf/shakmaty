#[cfg(feature = "alloc")]
use alloc::vec::Vec;
use core::{error, fmt};

#[cfg(feature = "alloc")]
use crate::ByRole;
use crate::{Bitboard, Move, Position, Rank, Role, Square, attacks};

/// A compactly encoded sequence of legal moves, usually about 6 bits per
/// move.
///
/// Each move is played in a position, which is not included in the encoding
/// and must be provided out of band. Typically the moves are played
/// consecutively from a starting position, but this is not required.
///
/// Supports [`Position`] implementations where all legal moves are pseudo-legal
/// according to the usual piece movement rules, or drops in variants with
/// [pockets](Position::pockets()).
///
/// # Packing
///
/// ```
/// use shakmaty::{Chess, Position, packed::PackedMoves, san::San};
///
/// let mut pos = Chess::default();
/// let mut encoder = PackedMoves::encoder();
/// for san in ["e4", "e5", "Nf3"] {
///     let m = san.parse::<San>()?.to_move(&pos)?;
///     encoder.encode_next(&pos, m);
///     pos.play_unchecked(m);
/// }
/// let packed = encoder.finish();
/// assert_eq!(packed.as_bytes().len(), 3);
/// # Ok::<_, Box<dyn core::error::Error>>(())
/// ```
///
/// # Unpacking
///
/// ```
/// # use shakmaty::{Square, Role, Move};
/// use shakmaty::{Chess, Position, packed::PackedMovesDecoder};
///
/// # let mut start = Chess::default();
/// # let m = Move::Normal { role: Role::Pawn, from: Square::E2, to: Square::E4, capture: None, promotion: None };
/// # let packed = shakmaty::packed::PackedMoves::encode_and_play(&mut start, [m]);
/// # let bytes = packed.as_bytes();
/// let mut pos = Chess::default();
/// let mut decoder = PackedMovesDecoder::new(bytes)?;
/// while let Some(m) = decoder.decode_next(&pos)? {
///     pos.play_unchecked(m);
/// }
/// # assert_eq!(pos, start);
/// # Ok::<_, shakmaty::packed::UnpackMovesError>(())
/// ```
///
/// # Codec
///
/// Described at <https://backscattering.de/chess/packed-moves/>.
#[cfg(feature = "alloc")]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct PackedMoves {
    inner: Vec<u8>,
}

#[cfg(feature = "alloc")]
impl PackedMoves {
    /// Start encoding a sequence of moves.
    pub fn encoder() -> PackedMovesEncoder {
        PackedMovesEncoder::default()
    }

    /// Start encoding a sequence of moves, with preallocated space sufficient
    /// for most games with the given number of moves.
    pub fn encoder_with_capacity(plies: usize) -> PackedMovesEncoder {
        PackedMovesEncoder {
            writer: BitWriter {
                buf: Vec::with_capacity(plies + 1),
                ..BitWriter::default()
            },
        }
    }

    /// Encode the given moves, also playing them on the given position.
    ///
    /// # Panics
    ///
    /// It is the callers responsibility to ensure that the moves are legal.
    /// See [`PackedMovesEncoder::encode_next()`] and
    /// [`Position::play_unchecked()`].
    pub fn encode_and_play<P: Position>(
        pos: &mut P,
        moves: impl IntoIterator<Item = Move>,
    ) -> PackedMoves {
        let moves = moves.into_iter();
        let mut encoder = PackedMoves::encoder_with_capacity(moves.size_hint().0);
        for m in moves {
            encoder.encode_next(pos, m);
            pos.play_unchecked(m);
        }
        encoder.finish()
    }

    /// Start decoding the sequence of moves.
    pub fn decode(&self) -> PackedMovesDecoder<'_> {
        PackedMovesDecoder::new(&self.inner).expect("terminated")
    }

    /// Wrap a given byte representation.
    ///
    /// # Errors
    ///
    /// Errors if the end marker is missing. Success does not guarantee that the
    /// moves can later be decoded, let alone that they are legal.
    pub fn try_from_bytes(bytes: Vec<u8>) -> Result<PackedMoves, UnpackMovesError> {
        PackedMovesDecoder::new(&bytes)?;
        Ok(PackedMoves { inner: bytes })
    }

    /// Get the packed byte representation.
    pub fn as_bytes(&self) -> &[u8] {
        &self.inner
    }

    /// Unwrap the packed byte representation.
    pub fn into_bytes(self) -> Vec<u8> {
        self.inner
    }
}

#[cfg(all(feature = "alloc", feature = "serde"))]
impl serde::Serialize for PackedMoves {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_bytes(self.as_bytes())
    }
}

#[cfg(all(feature = "alloc", feature = "serde"))]
impl<'de> serde::Deserialize<'de> for PackedMoves {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        struct PackedMovesVisitor;

        impl serde::de::Visitor<'_> for PackedMovesVisitor {
            type Value = PackedMoves;

            fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
                f.write_str("packed moves bytes")
            }

            fn visit_bytes<E>(self, value: &[u8]) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                self.visit_byte_buf(value.to_vec())
            }

            fn visit_byte_buf<E>(self, value: Vec<u8>) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                PackedMoves::try_from_bytes(value).map_err(serde::de::Error::custom)
            }
        }

        deserializer.deserialize_byte_buf(PackedMovesVisitor)
    }
}

#[cfg(all(feature = "alloc", feature = "bincode"))]
impl bincode::Encode for PackedMoves {
    fn encode<E: bincode::enc::Encoder>(
        &self,
        encoder: &mut E,
    ) -> Result<(), bincode::error::EncodeError> {
        self.inner.encode(encoder)
    }
}

#[cfg(all(feature = "alloc", feature = "bincode"))]
impl<Config> bincode::Decode<Config> for PackedMoves {
    fn decode<D: bincode::de::Decoder>(
        decoder: &mut D,
    ) -> Result<Self, bincode::error::DecodeError> {
        PackedMoves::try_from_bytes(bincode::Decode::decode(decoder)?)
            .map_err(|_| bincode::error::DecodeError::Other("invalid PackedMoves"))
    }
}

#[cfg(all(feature = "alloc", feature = "bincode"))]
bincode::impl_borrow_decode!(PackedMoves);

/// Incrementally encodes [`PackedMoves`].
#[cfg(feature = "alloc")]
#[derive(Debug, Clone, Default)]
pub struct PackedMovesEncoder {
    writer: BitWriter,
}

#[cfg(feature = "alloc")]
impl PackedMovesEncoder {
    /// Append a move, to be played in the given position.
    ///
    /// It is the callers responsibility to ensure that the move is legal.
    /// Otherwise the encoding of the entire sequence is unspecified.
    ///
    /// # Panics
    ///
    /// Panics if the target square is not pseudo-legal for the moving piece.
    /// Other illegal moves are not necessarily detected.
    #[inline]
    pub fn encode_next<P: Position>(&mut self, pos: &P, m: Move) {
        encode_move(&mut self.writer, pos, m);
    }

    pub fn finish(self) -> PackedMoves {
        PackedMoves {
            inner: self.writer.finish(),
        }
    }
}

/// Incrementally decodes `PackedMoves`.
#[derive(Debug, Clone)]
pub struct PackedMovesDecoder<'a> {
    reader: BitReader<'a>,
}

impl<'a> PackedMovesDecoder<'a> {
    /// Start decoding the given byte representation.
    ///
    /// # Errors
    ///
    /// Errors if the end marker is missing.
    pub fn new(bytes: &'a [u8]) -> Result<PackedMovesDecoder<'a>, UnpackMovesError> {
        let reader = BitReader::new(bytes).ok_or(UnpackMovesError { _priv: () })?;
        Ok(PackedMovesDecoder { reader })
    }

    /// Decode the next move, to be played in the given position, or `None` at
    /// the end.
    ///
    /// The returned move is legal in the given position. See
    /// [`PackedMovesDecoder::decode_next_unchecked()`] for a
    /// slightly faster alternative, if the encoding is trusted.
    ///
    /// # Errors
    ///
    /// Invalid encoding for the given position, or illegal move.
    #[inline]
    pub fn decode_next<P: Position>(&mut self, pos: &P) -> Result<Option<Move>, UnpackMovesError> {
        match self.decode_next_unchecked(pos)? {
            Some(m) if !pos.is_legal_assuming_pseudo_legal(m) => {
                Err(UnpackMovesError { _priv: () })
            }
            m => Ok(m),
        }
    }

    /// Decode the next move, to be played in the given position, or `None` at
    /// the end, without checking that it is legal.
    ///
    /// Use only if the bytes are known to encode legal moves from the same
    /// starting position. Otherwise, the returned move might not be legal, so
    /// that [`Position::play_unchecked()`] may panic.
    ///
    /// # Errors
    ///
    /// Invalid encoding for the given position. Not all invalid encodings are
    /// detected.
    #[inline]
    pub fn decode_next_unchecked<P: Position>(
        &mut self,
        pos: &P,
    ) -> Result<Option<Move>, UnpackMovesError> {
        if self.reader.pos >= self.reader.len {
            return Ok(None);
        }
        decode_move(&mut self.reader, pos)
            .filter(|_| self.reader.pos <= self.reader.len)
            .map(Some)
            .ok_or(UnpackMovesError { _priv: () })
    }
}

/// Error when unpacking an invalid encoding of moves.
#[derive(Debug, Clone)]
pub struct UnpackMovesError {
    _priv: (),
}

impl fmt::Display for UnpackMovesError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("invalid packed moves encoding")
    }
}

impl error::Error for UnpackMovesError {}

#[inline]
fn bits_for(slots: usize) -> u32 {
    usize::BITS - slots.saturating_sub(1).leading_zeros()
}

#[inline]
fn piece_slots<P: Position>(pos: &P) -> usize {
    pos.us().count() + usize::from(pos.pockets().is_some())
}

#[inline]
fn pseudo_legal_targets<P: Position>(pos: &P, role: Role, from: Square) -> Bitboard {
    match role {
        Role::Pawn => {
            let forward = pos.turn().fold_wb(8, -8);
            let one_step = Bitboard::from_square(from).shift(forward) & !pos.board().occupied();
            let two_step = one_step.shift(forward)
                & !pos.board().occupied()
                & pos.turn().fold_wb(Bitboard::SOUTH, Bitboard::NORTH);
            let ep = pos
                .maybe_ep_square()
                .map_or(Bitboard::EMPTY, Bitboard::from_square);
            let captures = attacks::pawn_attacks(pos.turn(), from) & (pos.them() | ep);
            one_step | two_step | captures
        }
        Role::King => {
            let mut targets = attacks::king_attacks(from) & !pos.us();
            if from.rank() == pos.turn().backrank() {
                targets.add(pos.castles().castling_rights() & pos.turn().backrank());
            }
            targets
        }
        _ => attacks::attacks(from, role.of(pos.turn()), pos.board().occupied()) & !pos.us(),
    }
}

#[cfg(feature = "alloc")]
#[inline]
fn role_index(role: Role) -> u64 {
    u64::from(role) - 1
}

#[cfg(feature = "alloc")]
#[inline]
fn square_index(sq: Square, mask: Bitboard) -> u64 {
    (mask & Bitboard((1 << u32::from(sq)) - 1)).count() as u64
}

#[cfg(feature = "alloc")]
#[inline]
fn pseudo_legal_targets_branchless<P: Position>(pos: &P, role: Role, from: Square) -> Bitboard {
    if role == Role::Pawn {
        return pseudo_legal_targets(pos, Role::Pawn, from);
    }

    // Look up all kinds of piece attacks and mask them, instead of branching on
    // the role, which is hard to predict. This is faster for encoding, but
    // slower for decoding, where it does not reduce the number of mispredicted
    // branches. Compilers tend to turn computed masks back into branches, so
    // use a table.
    const N: Bitboard = Bitboard::EMPTY;
    const Y: Bitboard = Bitboard::FULL;
    static MASKS: ByRole<[Bitboard; 4]> = ByRole {
        pawn: [N, N, N, N],
        knight: [Y, N, N, N],
        bishop: [N, Y, N, N],
        rook: [N, N, Y, N],
        queen: [N, Y, Y, N],
        king: [N, N, N, Y],
    };
    let [knight, bishop, rook, king] = *MASKS.get(role);

    let occupied = pos.board().occupied();
    let mut targets = (attacks::knight_attacks(from) & knight)
        | (attacks::bishop_attacks(from, occupied) & bishop)
        | (attacks::rook_attacks(from, occupied) & rook)
        | (attacks::king_attacks(from) & king);
    targets &= !pos.us();

    let castling = pos.castles().castling_rights() & pos.turn().backrank();
    if (role == Role::King) & (from.rank() == pos.turn().backrank()) & castling.any() {
        targets |= castling;
    }
    targets
}

#[cfg(feature = "alloc")]
fn encode_move<P: Position>(writer: &mut BitWriter, pos: &P, m: Move) {
    let piece_bits = bits_for(piece_slots(pos));
    if let Some(from) = m.from() {
        let targets = pseudo_legal_targets_branchless(pos, m.role(), from);
        assert!(
            targets.contains(m.to()),
            "target square of encoded move must be pseudo-legal"
        );
        let target_bits = bits_for(targets.count());

        // Combine into a single write.
        let mut value =
            square_index(from, pos.us()) | (square_index(m.to(), targets) << piece_bits);
        let mut bits = piece_bits + target_bits;
        if let Some(promotion) = m.promotion() {
            value |= role_index(promotion) << bits;
            bits += bits_for(6);
        }
        writer.write(value, bits.max(1)); // Force at least one bit per move
    } else {
        writer.write(pos.us().count() as u64, piece_bits);
        writer.write(role_index(m.role()), bits_for(6));
        writer.write(u64::from(m.to()), bits_for(64));
    }
}

#[inline]
fn decode_move<P: Position>(reader: &mut BitReader<'_>, pos: &P) -> Option<Move> {
    let piece_bits = bits_for(piece_slots(pos));
    let piece_index = reader.read(piece_bits) as usize;

    let Some(from) = pos.us().nth(piece_index) else {
        return if piece_index < piece_slots(pos) {
            Some(Move::Put {
                role: read_role(reader)?,
                to: Square::new(reader.read(bits_for(64)) as u32),
            })
        } else {
            None
        };
    };

    let role = pos.board().role_at(from)?;
    let targets = pseudo_legal_targets(pos, role, from);
    let target_bits = bits_for(targets.count());
    let to = targets.nth(reader.read(target_bits) as usize)?;

    // Deliberately fused with &, to make a single rarely taken branch.
    let promotion = if (role == Role::Pawn) & (to.rank() == pos.turn().relative_rank(Rank::Eighth))
    {
        Some(read_role(reader)?)
    } else {
        if piece_bits == 0 && target_bits == 0 && reader.read(1) != 0 {
            return None;
        }
        None
    };

    let castle = (role == Role::King) & pos.us().contains(to);
    let en_passant =
        (role == Role::Pawn) & (from.file() != to.file()) & !pos.board().occupied().contains(to);
    Some(if castle {
        Move::Castle {
            king: from,
            rook: to,
        }
    } else if en_passant {
        Move::EnPassant { from, to }
    } else {
        Move::Normal {
            role,
            from,
            capture: pos.board().role_at(to),
            to,
            promotion,
        }
    })
}

#[inline]
fn read_role(reader: &mut BitReader<'_>) -> Option<Role> {
    Role::try_from(reader.read(bits_for(6)) + 1).ok()
}

#[cfg(feature = "alloc")]
#[derive(Debug, Clone, Default)]
struct BitWriter {
    buf: Vec<u8>,
    /// Bits not yet written to the buffer, fewer than 32 between writes.
    acc: u64,
    len: u32,
}

#[cfg(feature = "alloc")]
impl BitWriter {
    #[inline]
    fn write(&mut self, value: u64, bits: u32) {
        debug_assert!(bits <= 32);
        self.acc |= value << self.len;
        self.len += bits;
        if self.len >= 32 {
            self.buf.extend_from_slice(&(self.acc as u32).to_le_bytes());
            self.acc >>= 32;
            self.len -= 32;
        }
    }

    fn finish(mut self) -> Vec<u8> {
        self.write(1, 1);
        let tail = self.len.div_ceil(8) as usize;
        self.buf.extend_from_slice(&self.acc.to_le_bytes()[..tail]);
        self.buf
    }
}

#[derive(Debug, Clone)]
struct BitReader<'a> {
    bytes: &'a [u8],
    /// Position in bits.
    pos: usize,
    /// Number of bits before the end marker.
    len: usize,
    /// Last (up to) 8 bytes, zero padded, so that every read is a fixed size
    /// load.
    tail: u64,
    tail_start: usize,
}

impl<'a> BitReader<'a> {
    fn new(bytes: &'a [u8]) -> Option<BitReader<'a>> {
        let last = *bytes.last().filter(|b| **b != 0)?;
        Some(BitReader {
            bytes,
            pos: 0,
            len: bytes.len() * 8 - last.leading_zeros() as usize - 1,
            tail: match bytes.last_chunk() {
                Some(chunk) => u64::from_le_bytes(*chunk),
                None => bytes
                    .iter()
                    .rev()
                    .fold(0, |acc, b| (acc << 8) | u64::from(*b)),
            },
            tail_start: bytes.len().saturating_sub(8),
        })
    }

    /// Reads up to 56 bits. Unspecified, but does not panic, when reading past
    /// the end.
    #[inline]
    fn read(&mut self, bits: u32) -> u64 {
        debug_assert!(bits <= 56);
        let start = self.pos / 8;
        let word = if start < self.tail_start {
            u64::from_le_bytes(*self.bytes[start..].first_chunk().expect("before tail"))
        } else {
            self.tail.wrapping_shr(8 * (start - self.tail_start) as u32)
        };
        let value = (word >> (self.pos % 8)) & ((1 << bits) - 1);
        self.pos += bits as usize;
        value
    }
}

#[cfg(all(test, feature = "alloc"))]
mod tests {
    use super::*;
    use crate::{CastlingMode, Chess, fen::Fen, san::San};

    fn assert_roundtrip<P: Position + Clone>(start: &P, moves: &[Move]) -> PackedMoves {
        let packed = PackedMoves::encode_and_play(&mut start.clone(), moves.iter().copied());
        let packed = PackedMoves::try_from_bytes(packed.into_bytes()).expect("terminated");

        let mut pos = start.clone();
        let mut decoder = packed.decode();
        for &m in moves {
            let unchecked = decoder.clone().decode_next_unchecked(&pos);
            assert_eq!(unchecked.expect("valid"), Some(m));
            assert_eq!(decoder.decode_next(&pos).expect("valid"), Some(m));
            pos.play_unchecked(m);
        }
        assert_eq!(decoder.decode_next(&pos).expect("valid"), None);
        packed
    }

    fn assert_sans<P: Position + Clone>(start: &P, sans: &str, expected: &[u8]) {
        let mut pos = start.clone();
        let mut moves = Vec::new();
        for san in sans.split_ascii_whitespace() {
            let m = san
                .parse::<San>()
                .expect("valid san")
                .to_move(&pos)
                .expect("legal move");
            pos.play_unchecked(m);
            moves.push(m);
        }
        assert_eq!(assert_roundtrip(start, &moves).as_bytes(), expected);
    }

    fn position<P: Position + crate::FromSetup>(fen: &str) -> P {
        fen.parse::<Fen>()
            .expect("valid fen")
            .into_position(CastlingMode::Chess960)
            .unwrap_or_else(|_| panic!("legal position"))
    }

    #[cfg(feature = "variant")]
    #[test]
    fn test_random_games() {
        use crate::variant::{Variant, VariantPosition};

        let mut seed = 1u64;
        for variant in Variant::ALL {
            for _ in 0..20 {
                let start = VariantPosition::new(variant);
                let mut pos = start.clone();
                let mut moves = Vec::new();
                for _ in 0..200 {
                    let legals = pos.legal_moves();
                    if legals.is_empty() {
                        break;
                    }
                    seed ^= seed << 13;
                    seed ^= seed >> 7;
                    seed ^= seed << 17;
                    let m = legals[(seed % legals.len() as u64) as usize];
                    pos.play_unchecked(m);
                    moves.push(m);
                }
                assert_roundtrip(&start, &moves);
            }
        }
    }

    #[cfg(feature = "variant")]
    #[test]
    fn test_legality() {
        use crate::variant::{Variant, VariantPosition};

        fn assert_legality(pos: &VariantPosition) {
            let mut accepted = 0;
            let mut check = |m| {
                let legal = pos.is_legal(m);
                assert_eq!(
                    pos.is_legal_assuming_pseudo_legal(m),
                    legal,
                    "{m:?} in {pos:?}"
                );
                accepted += usize::from(legal);
            };

            // Everything that can be encoded in this position.
            for piece_index in 0..piece_slots(pos) {
                for bits in 0..1 << 9 {
                    let mut writer = BitWriter::default();
                    writer.write(piece_index as u64, bits_for(piece_slots(pos)));
                    writer.write(bits, 9);
                    let bytes = writer.finish();
                    let mut reader = BitReader::new(&bytes).expect("terminated");
                    if let Some(m) = decode_move(&mut reader, pos) {
                        // Visit each move only once, with unused bits zero.
                        let used = reader.pos as u32 - bits_for(piece_slots(pos));
                        if bits >> used == 0 {
                            check(m);
                        }
                    }
                }
            }
            assert_eq!(accepted, pos.legal_moves().len(), "{pos:?}");
        }

        let mut seed = 1u64;
        for variant in Variant::ALL {
            for _ in 0..2 {
                let mut pos = VariantPosition::new(variant);
                for _ in 0..100 {
                    assert_legality(&pos);
                    let legals = pos.legal_moves();
                    if legals.is_empty() {
                        break;
                    }
                    seed ^= seed << 13;
                    seed ^= seed >> 7;
                    seed ^= seed << 17;
                    pos.play_unchecked(legals[(seed % legals.len() as u64) as usize]);
                }
            }
        }
    }

    #[allow(clippy::unusual_byte_groupings)] // Grouped by meaning
    #[test]
    fn test_illegal() {
        for (fen, bytes) in [
            // Castling through a piece, Ke1xa1
            ("4k3/8/8/8/8/8/8/R2QK3 w Q - 0 1", &[0b1_0_0010][..]),
            // Castling out of check
            ("4r1k1/8/8/8/8/8/8/4K2R w K - 0 1", &[0b1_010_0]),
            // Pinned knight
            ("4r1k1/8/8/8/8/8/4N3/4K3 w - - 0 1", &[0b1_000_1]),
            // En passant discovers a check along the rank
            ("8/8/8/K2pP2r/8/8/8/7k w - d6 0 1", &[0b1_0_1]),
            // Promotion to pawn and king
            ("8/P7/8/8/8/8/8/k6K w - - 0 1", &[0b1_000_1]),
            ("8/P7/8/8/8/8/8/k6K w - - 0 1", &[0b1_101_1]),
        ] {
            let pos = position::<Chess>(fen);
            let mut decoder = PackedMovesDecoder::new(bytes).expect("terminated");
            let m = decoder.clone().decode_next_unchecked(&pos);
            let m = m.expect("pseudo-legal").expect("not at end");
            assert!(!pos.is_legal(m), "{m:?} in {fen}");
            assert!(decoder.decode_next(&pos).is_err(), "{m:?} in {fen}");
        }
    }

    #[test]
    fn test_empty() {
        assert_sans(&Chess::default(), "", &[1]);
    }

    #[test]
    fn test_bit_order() {
        assert_sans(&Chess::default(), "e4", &[0b0011_1100]);
    }

    #[test]
    fn test_castling() {
        assert_sans(
            &Chess::default(),
            "e4 e5 Nf3 Nc6 Bc4 Nf6 O-O Nxe4 d4 exd4 Re1",
            &[156, 88, 185, 228, 144, 130, 28, 20],
        );
    }

    #[test]
    fn test_promotion() {
        assert_sans(
            &position::<Chess>("8/P7/8/8/8/8/8/k6K w - - 0 1"),
            "a8=N",
            &[19],
        );
    }

    #[test]
    fn test_forced_moves() {
        // shoopi, www.chess.com 6/11/2013, Mate In 8
        assert_sans(
            &position::<Chess>("rk1KB3/b1q1QQQR/bnqQ1q2/1Rq1Q1q1/2q1rQ1q/6B1/6QQ/8 w - - 0 1"),
            "Qxc7+ Qxc7+ Qxc7+ Qxc7+ Qxc7+ Qxc7+ Bxc7+ Kb7+ Bb8+",
            &[150, 215, 226, 225, 113, 128, 98, 100, 26],
        );
    }

    #[cfg(feature = "variant")]
    #[test]
    fn test_forced_en_passant() {
        assert_sans(
            &position::<crate::variant::Antichess>("8/3p4/4p3/4P3/8/8/8/8 b - - 0 1"),
            "d5 exd6",
            &[9],
        );
    }

    #[cfg(feature = "variant")]
    #[test]
    fn test_drops() {
        assert_sans(
            &crate::variant::Crazyhouse::default(),
            "e4 d5 exd5 Qxd5 P@e4 Qxe4+ Qe2 P@d3",
            &[236, 240, 40, 15, 14, 204, 240, 152, 2],
        );
    }

    #[test]
    #[should_panic(expected = "must be pseudo-legal")]
    fn test_encode_not_pseudo_legal() {
        PackedMoves::encoder().encode_next(
            &Chess::default(),
            Move::Normal {
                role: Role::Knight,
                from: Square::B1,
                capture: None,
                to: Square::C4,
                promotion: None,
            },
        );
    }

    #[test]
    fn test_invalid() {
        assert!(PackedMovesDecoder::new(&[]).is_err());
        assert!(PackedMovesDecoder::new(&[1, 0]).is_err());

        // First piece is the rook on a1, which has no moves
        let mut decoder = PackedMovesDecoder::new(&[0b1_0000]).expect("terminated");
        assert!(decoder.decode_next(&Chess::default()).is_err());

        // Ends in the middle of a move
        let mut decoder = PackedMovesDecoder::new(&[0b1000]).expect("terminated");
        assert!(decoder.decode_next(&Chess::default()).is_err());
    }

    #[cfg(feature = "bincode")]
    #[test]
    fn test_bincode() {
        let config = bincode::config::standard();

        let packed = PackedMoves {
            inner: [1; 300].to_vec(),
        };
        let encoded = bincode::encode_to_vec(&packed, config).unwrap();
        let (decoded, decoded_bytes): (PackedMoves, usize) =
            bincode::decode_from_slice(&encoded, config).unwrap();
        assert_eq!((&packed, encoded.len()), (&decoded, decoded_bytes));

        let encoded = bincode::encode_to_vec([0u8; 3].as_slice(), config).unwrap();
        assert!(bincode::decode_from_slice::<PackedMoves, _>(&encoded, config).is_err());
    }

    #[cfg(feature = "serde")]
    #[test]
    fn test_deserialize() {
        use serde::{
            Deserialize,
            de::value::{BytesDeserializer, Error},
        };

        let deserialize = |bytes| PackedMoves::deserialize(BytesDeserializer::<Error>::new(bytes));
        assert_eq!(deserialize(&[2, 1]).unwrap().as_bytes(), &[2, 1]);
        assert!(deserialize(&[1, 0]).is_err());
    }
}
