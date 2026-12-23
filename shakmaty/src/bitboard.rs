//! Sets of squares.

use core::{fmt, fmt::Write, iter::FusedIterator, ops};

use crate::{File, Rank, Square};

/// A set of [squares](super::Square) represented by a 64 bit
/// integer mask.
///
/// # Examples
///
/// ```
/// use shakmaty::Bitboard;
///
/// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
/// // . 1 1 1 1 . . .
/// // . 1 . . . 1 . .
/// // . 1 . . . 1 . .
/// // . 1 . . 1 . . .
/// // . 1 1 1 . . . .
/// // . 1 . 1 . . . .
/// // . 1 . . 1 . . .
/// // . 1 . . . 1 . .
/// ```
#[cfg_attr(feature = "arbitrary", derive(arbitrary::Arbitrary))]
#[derive(Copy, Clone, Eq, PartialEq, Ord, PartialOrd, Hash, Default)]
pub struct Bitboard(pub u64);

impl Bitboard {
    /// A bitboard with a single square.
    #[inline]
    pub const fn from_square(sq: Square) -> Bitboard {
        Bitboard(1 << sq.to_u32())
    }

    /// Returns the bitboard containing all squares of the given rank.
    #[inline]
    pub const fn from_rank(rank: Rank) -> Bitboard {
        Bitboard(RANKS[rank.to_usize()])
    }

    /// Returns the bitboard containing all squares of the given file.
    #[inline]
    pub const fn from_file(file: File) -> Bitboard {
        Bitboard(FILE_A << file.to_u32())
    }

    /// Silently overflowing bitwise shift with a signed offset, `<<` for
    /// positive values and `>>` for negative values.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.shift(-8), Bitboard(0x001e_2222_120e_0a12));
    /// // . . . . . . . .
    /// // . 1 1 1 1 . . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . 1 . . .
    /// // . 1 1 1 . . . .
    /// // . 1 . 1 . . . .
    /// // . 1 . . 1 . . .
    ///
    /// assert_eq!(bitboard.shift(64), Bitboard(0));
    /// assert_eq!(bitboard.shift(i32::MIN), Bitboard(0));
    /// ```
    #[must_use]
    #[inline]
    pub const fn shift(self, offset: i32) -> Bitboard {
        Bitboard(if offset > 63 {
            0
        } else if offset >= 0 {
            self.0 << offset
        } else if offset >= -63 {
            self.0 >> -offset
        } else {
            0
        })
    }

    /// Tests if `self` is non-empty.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert!(Bitboard::BACKRANKS.any());
    /// ```
    #[must_use]
    #[inline]
    pub const fn any(self) -> bool {
        self.0 != 0
    }

    /// Tests if `self` is empty.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert!(Bitboard::EMPTY.is_empty());
    /// ```
    #[inline]
    pub const fn is_empty(self) -> bool {
        self.0 == 0
    }

    /// Tests if `self` contains the given square.
    #[inline]
    pub const fn contains(self, sq: Square) -> bool {
        self.intersects_const(Bitboard::from_square(sq))
    }

    /// Adds `squares`.
    #[inline]
    pub fn add<T: Into<Bitboard>>(&mut self, squares: T) {
        self.add_const(squares.into());
    }

    #[inline]
    pub const fn add_const(&mut self, squares: Bitboard) {
        self.0 |= squares.0;
    }

    /// Toggles `squares`.
    #[inline]
    pub fn toggle<T: Into<Bitboard>>(&mut self, squares: T) {
        self.toggle_const(squares.into());
    }

    #[inline]
    pub const fn toggle_const(&mut self, squares: Bitboard) {
        self.0 ^= squares.0;
    }

    /// Discards `squares`.
    #[inline]
    pub fn discard<T: Into<Bitboard>>(&mut self, squares: T) {
        self.discard_const(squares.into());
    }

    #[inline]
    pub const fn discard_const(&mut self, squares: Bitboard) {
        self.0 &= !squares.0;
    }

    /// Removes a square from the bitboard.
    ///
    /// Returns `true` if the square was in the set. Use
    /// [`Bitboard::discard()`] if you do not care about the return value.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::{Bitboard, Square};
    ///
    /// let mut bitboard = Bitboard::FULL;
    /// assert_eq!(bitboard.remove(Square::E4), true);
    /// assert_eq!(bitboard.remove(Square::E4), false);
    /// ```
    #[must_use = "use Bitboard::discard() if return value is not needed"]
    #[inline]
    pub const fn remove(&mut self, sq: Square) -> bool {
        if self.contains(sq) {
            self.toggle_const(Bitboard::from_square(sq));
            true
        } else {
            false
        }
    }

    /// Conditionally adds or discards `square`.
    #[inline]
    pub const fn set(&mut self, square: Square, v: bool) {
        if v {
            self.add_const(Bitboard::from_square(square));
        } else {
            self.discard_const(Bitboard::from_square(square));
        }
    }

    /// Adds `square`, returning whether the square was newly added.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::{Bitboard, Square};
    ///
    /// let mut bitboard = Bitboard::EMPTY;
    /// assert_eq!(bitboard.insert(Square::A1), true);
    /// assert_eq!(bitboard.insert(Square::A1), false);
    /// ```
    #[must_use = "use Bitboard::add() if return value is not needed"]
    #[inline]
    pub const fn insert(&mut self, square: Square) -> bool {
        if self.contains(square) {
            false
        } else {
            self.add_const(Bitboard::from_square(square));
            true
        }
    }

    /// Clears all squares.
    #[inline]
    pub const fn clear(&mut self) {
        self.0 = 0;
    }

    /// Returns the intersection of `self` and `squares`. Equivalent to bitwise `&`.
    #[must_use]
    #[inline]
    pub fn intersect<T: Into<Bitboard>>(self, squares: T) -> Bitboard {
        self.intersect_const(squares.into())
    }

    #[must_use]
    #[inline]
    pub const fn intersect_const(self, squares: Bitboard) -> Bitboard {
        Bitboard(self.0 & squares.0)
    }

    /// Tests if `self` and `squares` intersect.
    #[inline]
    pub fn intersects<T: Into<Bitboard>>(self, squares: T) -> bool {
        self.intersects_const(squares.into())
    }

    #[inline]
    pub const fn intersects_const(self, squares: Bitboard) -> bool {
        self.intersect_const(squares).any()
    }

    /// Returns the union of `self` and `squares`. Equivalent to bitwise `|`.
    #[doc(alias = "union")]
    #[must_use]
    #[inline]
    pub fn with<T: Into<Bitboard>>(self, squares: T) -> Bitboard {
        self.with_const(squares.into())
    }

    /// Same as the `with` method, but usable in `const` contexts.
    #[must_use]
    #[inline]
    pub const fn with_const(self, squares: Bitboard) -> Bitboard {
        Bitboard(self.0 | squares.0)
    }

    /// Returns `self` without `squares` (set difference).
    #[doc(alias = "difference")]
    #[must_use]
    #[inline]
    pub fn without<T: Into<Bitboard>>(self, squares: T) -> Bitboard {
        self.without_const(squares.into())
    }

    /// Same as the `without` method, but usable in `const` contexts.
    #[must_use]
    #[inline]
    pub const fn without_const(self, squares: Bitboard) -> Bitboard {
        Bitboard(self.0 & !squares.0)
    }

    /// Returns all squares that are in `self` or `squares` but not in both
    /// (symmetric set difference). Equivalent to bitwise `^`.
    #[doc(alias = "symmetric_difference", alias = "xor")]
    #[must_use]
    #[inline]
    pub fn toggled<T: Into<Bitboard>>(self, squares: T) -> Bitboard {
        self.toggled_const(squares.into())
    }

    /// Same as the `toggled` method, but usable in `const` contexts.
    #[must_use]
    #[inline]
    pub const fn toggled_const(self, squares: Bitboard) -> Bitboard {
        Bitboard(self.0 ^ squares.0)
    }

    /// Tests if `self` and `other` are disjoint.
    #[inline]
    pub fn is_disjoint<T: Into<Bitboard>>(self, other: T) -> bool {
        self.is_disjoint_const(other.into())
    }

    /// Same as the `is_disjoint` method, but usable in `const` contexts.
    #[inline]
    pub const fn is_disjoint_const(self, other: Bitboard) -> bool {
        !self.intersects_const(other)
    }

    /// Tests if `self` is a subset of `other`.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert!(Bitboard::DARK_SQUARES.is_subset(Bitboard::FULL));
    /// ```
    #[inline]
    pub fn is_subset<T: Into<Bitboard>>(self, other: T) -> bool {
        self.is_subset_const(other.into())
    }

    /// Same as the `is_subset` method, but usable in `const` contexts.
    pub const fn is_subset_const(self, other: Bitboard) -> bool {
        self.without_const(other).is_empty()
    }

    /// Tests if `self` is a superset of `other`.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert!(Bitboard::FULL.is_superset(Bitboard::LIGHT_SQUARES));
    /// ```
    #[inline]
    pub fn is_superset<T: Into<Bitboard>>(self, other: T) -> bool {
        self.is_superset_const(other.into())
    }

    /// Same as the `is_superset` method, but usable in `const` contexts.
    pub const fn is_superset_const(self, other: Bitboard) -> bool {
        other.is_subset_const(self)
    }

    /// Removes and returns the first square, if any.
    #[must_use = "use Bitboard::discard_first() if return value is not needed"]
    #[inline]
    pub const fn pop_front(&mut self) -> Option<Square> {
        let square = self.first();
        self.discard_first();
        square
    }

    /// Returns the first square, if any.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::{Bitboard, Square};
    ///
    /// assert_eq!(Bitboard::EMPTY.first(), None);
    /// assert_eq!(Bitboard::FULL.first(), Some(Square::A1));
    /// ```
    #[inline]
    pub const fn first(self) -> Option<Square> {
        let Bitboard(mask) = self;
        match mask.lowest_one() {
            Some(index) => Some(Square::new(index)),
            None => None,
        }
    }

    /// Discards the first square.
    #[inline]
    pub const fn discard_first(&mut self) {
        *self = self.without_first();
    }

    /// Returns `self` without the first square.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert_eq!(Bitboard::EMPTY.without_first(), Bitboard::EMPTY);
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.without_first(), Bitboard(0x1e22_2212_0e0a_1220));
    /// // . 1 1 1 1 . . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . 1 . . .
    /// // . 1 1 1 . . . .
    /// // . 1 . 1 . . . .
    /// // . 1 . . 1 . . .
    /// // . 0 . . . 1 . .
    /// ```
    #[must_use]
    #[inline]
    pub const fn without_first(self) -> Bitboard {
        let Bitboard(mask) = self;
        Bitboard(mask & mask.wrapping_sub(1))
    }

    /// Returns the bitboard with only the first square of `self`.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert_eq!(Bitboard::EMPTY.isolate_first(), Bitboard::EMPTY);
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.isolate_first(), Bitboard(0x0000_0000_0000_0002));
    /// // . 0 0 0 0 . . .
    /// // . 0 . . . 0 . .
    /// // . 0 . . . 0 . .
    /// // . 0 . . 0 . . .
    /// // . 0 0 0 . . . .
    /// // . 0 . 0 . . . .
    /// // . 0 . . 0 . . .
    /// // . 1 . . . 0 . .
    /// ```
    #[must_use]
    #[inline]
    pub const fn isolate_first(self) -> Bitboard {
        let Bitboard(mask) = self;
        Bitboard(mask.isolate_lowest_one())
    }

    /// Removes and returns the last square, if any.
    #[inline]
    pub const fn pop_back(&mut self) -> Option<Square> {
        let square = self.last();
        self.discard_last();
        square
    }

    /// Returns the last square.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::{Bitboard, Square};
    ///
    /// assert_eq!(Bitboard::EMPTY.last(), None);
    /// assert_eq!(Bitboard::FULL.last(), Some(Square::H8));
    /// ```
    #[inline]
    pub const fn last(self) -> Option<Square> {
        let Bitboard(mask) = self;
        match mask.highest_one() {
            Some(index) => Some(Square::new(index)),
            None => None,
        }
    }

    /// Discards the last square.
    #[inline]
    pub const fn discard_last(&mut self) {
        *self = self.without_last();
    }

    /// Returns `self` without the last square.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert_eq!(Bitboard::EMPTY.without_last(), Bitboard::EMPTY);
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.without_last(), Bitboard(0x0e22_2212_0e0a_1222));
    /// // . 1 1 1 0 . . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . 1 . . .
    /// // . 1 1 1 . . . .
    /// // . 1 . 1 . . . .
    /// // . 1 . . 1 . . .
    /// // . 1 . . . 1 . .
    /// ```
    #[must_use = "use Bitboard::discard_last() if return value is not needed"]
    #[inline]
    pub const fn without_last(self) -> Bitboard {
        let Bitboard(mask) = self;
        Bitboard(mask & !mask.isolate_highest_one())
    }

    /// Returns the bitboard with only the last square of `self`.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert_eq!(Bitboard::EMPTY.isolate_last(), Bitboard::EMPTY);
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.isolate_last(), Bitboard(0x1000_0000_0000_0000));
    /// // . 0 0 0 1 . . .
    /// // . 0 . . . 0 . .
    /// // . 0 . . . 0 . .
    /// // . 0 . . 0 . . .
    /// // . 0 0 0 . . . .
    /// // . 0 . 0 . . . .
    /// // . 0 . . 0 . . .
    /// // . 0 . . . 0 . .
    /// ```
    #[must_use]
    #[inline]
    pub const fn isolate_last(self) -> Bitboard {
        let Bitboard(mask) = self;
        Bitboard(mask.isolate_highest_one())
    }

    /// Returns the number of squares in `self`.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// assert_eq!(Bitboard::CORNERS.count(), 4);
    /// ```
    #[doc(alias = "len")]
    #[inline]
    pub const fn count(self) -> usize {
        self.0.count_ones() as usize
    }

    /// Tests if there is more than one square in `self`.
    #[inline]
    pub const fn more_than_one(self) -> bool {
        self.without_first().any()
    }

    /// Gets the only square in the set, if there is exactly one.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::{Bitboard, Square, Rank};
    ///
    /// assert_eq!(Bitboard::from(Square::H5).single_square(), Some(Square::H5));
    /// assert_eq!(Bitboard::from(Rank::First).single_square(), None);
    /// ```
    #[inline]
    pub const fn single_square(self) -> Option<Square> {
        if self.more_than_one() {
            None
        } else {
            self.first()
        }
    }

    /// Returns the `n`-th square, if any.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::{Bitboard, Square};
    ///
    /// assert_eq!(Bitboard::CORNERS.nth(0), Some(Square::A1));
    /// assert_eq!(Bitboard::CORNERS.nth(1), Some(Square::H1));
    /// assert_eq!(Bitboard::CORNERS.nth(2), Some(Square::A8));
    /// assert_eq!(Bitboard::CORNERS.nth(3), Some(Square::H8));
    /// assert_eq!(Bitboard::CORNERS.nth(4), None);
    /// ```
    #[inline]
    pub fn nth(self, n: usize) -> Option<Square> {
        let Bitboard(mask) = self;

        #[cfg(all(feature = "std", target_arch = "x86_64", target_feature = "bmi2"))]
        if has_fast_pdep() {
            return if n < 64 {
                // SAFETY: The bmi2 target feature is enabled at compile time.
                Bitboard(unsafe { core::arch::x86_64::_pdep_u64(1 << n, mask) }).first()
            } else {
                None
            };
        }

        cfg_select! {
            any(
                all(target_arch = "x86_64", target_feature = "popcnt"),
                all(target_arch = "riscv64", target_feature = "zbb"),
            ) => nth_popcount(mask, n),
            _ => nth_broadword(mask, n),
        }
        .map(Square::new)
    }

    /// An iterator over the subsets of this bitboard.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// for subset in Bitboard::CENTER.carry_rippler() {
    ///     assert!(subset.is_subset(Bitboard::CENTER));
    /// }
    /// ```
    #[inline]
    pub const fn carry_rippler(self) -> CarryRippler {
        CarryRippler {
            bb: self.0,
            subset: 0,
            first: true,
        }
    }

    #[inline]
    pub fn for_each<F>(self, mut f: F)
    where
        F: FnMut(Square),
    {
        let Bitboard(mut mask) = self;
        while mask != 0 {
            f(Square::new(mask.trailing_zeros()));
            mask = mask & mask.wrapping_sub(1);
        }
    }

    /// Mirror the bitboard vertically.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.flip_vertical(), Bitboard(0x2212_0a0e_1222_221e));
    /// // . 1 . . . 1 . .
    /// // . 1 . . 1 . . .
    /// // . 1 . 1 . . . .
    /// // . 1 1 1 . . . .
    /// // . 1 . . 1 . . .
    /// // . 1 . . . 1 . .
    /// // . 1 . . . 1 . .
    /// // . 1 1 1 1 . . .
    /// ```
    #[doc(alias = "mirror")]
    #[must_use]
    #[inline]
    pub const fn flip_vertical(self) -> Bitboard {
        Bitboard(self.0.swap_bytes())
    }

    /// Mirror the bitboard horizontally.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.flip_horizontal(), Bitboard(0x7844_4448_7050_4844));
    /// // . . . 1 1 1 1 .
    /// // . . 1 . . . 1 .
    /// // . . 1 . . . 1 .
    /// // . . . 1 . . 1 .
    /// // . . . . 1 1 1 .
    /// // . . . . 1 . 1 .
    /// // . . . 1 . . 1 .
    /// // . . 1 . . . 1 .
    /// ```
    #[must_use]
    pub const fn flip_horizontal(self) -> Bitboard {
        // https://www.chessprogramming.org/Flipping_Mirroring_and_Rotating#Horizontal
        let k1 = 0x5555_5555_5555_5555;
        let k2 = 0x3333_3333_3333_3333;
        let k4 = 0x0f0f_0f0f_0f0f_0f0f;
        let x = self.0;
        let x = ((x >> 1) & k1) | ((x & k1) << 1);
        let x = ((x >> 2) & k2) | ((x & k2) << 2);
        let x = ((x >> 4) & k4) | ((x & k4) << 4);
        Bitboard(x)
    }

    /// Mirror the bitboard at the a1-h8 diagonal.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.flip_diagonal(), Bitboard(0x0000_6192_8c88_ff00));
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // 1 . . . . 1 1 .
    /// // . 1 . . 1 . . 1
    /// // . . 1 1 . . . 1
    /// // . . . 1 . . . 1
    /// // 1 1 1 1 1 1 1 1
    /// // . . . . . . . .
    /// ```
    #[must_use]
    pub const fn flip_diagonal(self) -> Bitboard {
        // https://www.chessprogramming.org/Flipping_Mirroring_and_Rotating#Diagonal
        let k1 = 0x5500_5500_5500_5500;
        let k2 = 0x3333_0000_3333_0000;
        let k4 = 0x0f0f_0f0f_0000_0000;
        let mut x = self.0;
        let t = k4 & (x ^ (x << 28));
        x ^= t ^ (t >> 28);
        let t = k2 & (x ^ (x << 14));
        x ^= t ^ (t >> 14);
        let t = k1 & (x ^ (x << 7));
        x ^= t ^ (t >> 7);
        Bitboard(x)
    }

    /// Mirror the bitboard at the h1-a8 diagonal.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.flip_anti_diagonal(), Bitboard(0x00ff_1131_4986_0000));
    /// // . . . . . . . .
    /// // 1 1 1 1 1 1 1 1
    /// // 1 . . . 1 . . .
    /// // 1 . . . 1 1 . .
    /// // 1 . . 1 . . 1 .
    /// // . 1 1 . . . . 1
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// ```
    #[must_use]
    pub const fn flip_anti_diagonal(self) -> Bitboard {
        // https://www.chessprogramming.org/Flipping_Mirroring_and_Rotating#Anti-Diagonal
        let k1 = 0xaa00_aa00_aa00_aa00;
        let k2 = 0xcccc_0000_cccc_0000;
        let k4 = 0xf0f0_f0f0_0f0f_0f0f;
        let mut x = self.0;
        let t = x ^ (x << 36);
        x ^= k4 & (t ^ (x >> 36));
        let t = k2 & (x ^ (x << 18));
        x ^= t ^ (t >> 18);
        let t = k1 & (x ^ (x << 9));
        x ^= t ^ (t >> 9);
        Bitboard(x)
    }

    /// Rotate the bitboard 90 degrees clockwise.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.rotate_90(), Bitboard(0x00ff_888c_9261_0000));
    /// // . . . . . . . .
    /// // 1 1 1 1 1 1 1 1
    /// // . . . 1 . . . 1
    /// // . . 1 1 . . . 1
    /// // . 1 . . 1 . . 1
    /// // 1 . . . . 1 1 .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// ```
    #[must_use]
    pub const fn rotate_90(self) -> Bitboard {
        self.flip_diagonal().flip_vertical()
    }

    /// Rotate the bitboard 180 degrees.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.rotate_180(), Bitboard(0x4448_5070_4844_4478));
    /// // . . 1 . . . 1 .
    /// // . . . 1 . . 1 .
    /// // . . . . 1 . 1 .
    /// // . . . . 1 1 1 .
    /// // . . . 1 . . 1 .
    /// // . . 1 . . . 1 .
    /// // . . 1 . . . 1 .
    /// // . . . 1 1 1 1 .
    /// ```
    #[must_use]
    #[inline]
    pub const fn rotate_180(self) -> Bitboard {
        Bitboard(self.0.reverse_bits())
    }

    /// Rotate the bitboard 270 degrees clockwise.
    ///
    /// # Examples
    ///
    /// ```
    /// use shakmaty::Bitboard;
    ///
    /// let bitboard = Bitboard(0x1e22_2212_0e0a_1222);
    /// assert_eq!(bitboard.rotate_270(), Bitboard(0x0000_8649_3111_ff00));
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . 1 1 . . . . 1
    /// // 1 . . 1 . . 1 .
    /// // 1 . . . 1 1 . .
    /// // 1 . . . 1 . . .
    /// // 1 1 1 1 1 1 1 1
    /// // . . . . . . . .
    /// ```
    #[must_use]
    pub const fn rotate_270(self) -> Bitboard {
        self.flip_vertical().flip_diagonal()
    }

    /// An empty bitboard.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::EMPTY;
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// ```
    pub const EMPTY: Bitboard = Bitboard(0);

    /// A bitboard containing all squares.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::FULL;
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// ```
    pub const FULL: Bitboard = Bitboard(!0);

    /// All dark squares.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::DARK_SQUARES;
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// ```
    pub const DARK_SQUARES: Bitboard = Bitboard(0xaa55_aa55_aa55_aa55);

    /// All light squares.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::LIGHT_SQUARES;
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// // 1 . 1 . 1 . 1 .
    /// // . 1 . 1 . 1 . 1
    /// ```
    pub const LIGHT_SQUARES: Bitboard = Bitboard(0x55aa_55aa_55aa_55aa);

    /// The four corner squares.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::CORNERS;
    /// // 1 . . . . . . 1
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // 1 . . . . . . 1
    /// ```
    pub const CORNERS: Bitboard = Bitboard(0x8100_0000_0000_0081);

    /// The edges of the board.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::EDGES;
    /// // 1 1 1 1 1 1 1 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 1 1 1 1 1 1 1
    /// ```
    pub const EDGES: Bitboard = Bitboard(0xff81_8181_8181_81ff);

    /// The backranks.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::BACKRANKS;
    /// // 1 1 1 1 1 1 1 1
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // 1 1 1 1 1 1 1 1
    /// ```
    pub const BACKRANKS: Bitboard = Bitboard(0xff00_0000_0000_00ff);

    /// The sides.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::SIDES;
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// // 1 . . . . . . 1
    /// ```
    pub const SIDES: Bitboard = Bitboard(0x8181_8181_8181_8181);

    /// The four center squares.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::CENTER;
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . 1 1 . . .
    /// // . . . 1 1 . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// ```
    pub const CENTER: Bitboard = Bitboard(0x0000_0018_1800_0000);

    /// The northern half of the board.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::NORTH;
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// ```
    pub const NORTH: Bitboard = Bitboard(0xffff_ffff_0000_0000);

    /// The southern half of the board.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::SOUTH;
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // . . . . . . . .
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// // 1 1 1 1 1 1 1 1
    /// ```
    pub const SOUTH: Bitboard = Bitboard(0x0000_0000_ffff_ffff);

    /// The western half of the board.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::WEST;
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// // 1 1 1 1 . . . .
    /// ```
    pub const WEST: Bitboard = Bitboard(0x0f0f_0f0f_0f0f_0f0f);

    /// The eastern half of the board.
    ///
    /// ```
    /// # use shakmaty::Bitboard;
    /// #
    /// # let bitboard = Bitboard::EAST;
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// // . . . . 1 1 1 1
    /// ```
    pub const EAST: Bitboard = Bitboard(0xf0f0_f0f0_f0f0_f0f0);
}

/// Rank masks.
const RANKS: [u64; 8] = {
    let mut masks = [0; 8];
    let mut i = 0;
    while i < 8 {
        masks[i] = 0xff << (i * 8);
        i += 1;
    }
    masks
};

const FILE_A: u64 = 0x0101_0101_0101_0101;

#[derive(Copy, Clone)]
pub(crate) enum Direction {
    NorthWest,
    NorthEast,
    SouthWest,
    SouthEast,
}

impl Direction {
    #[inline(always)]
    pub const fn offset(self) -> i32 {
        match self {
            Direction::NorthWest => 7,
            Direction::SouthWest => -9,
            Direction::NorthEast => 9,
            Direction::SouthEast => -7,
        }
    }

    #[inline(always)]
    pub const fn translate(self, bitboard: Bitboard) -> Bitboard {
        Bitboard(match self {
            Direction::NorthWest => (bitboard.0 & !FILE_A) << 7,
            Direction::SouthWest => (bitboard.0 & !FILE_A) >> 9,
            Direction::NorthEast => (bitboard.0 << 9) & !FILE_A,
            Direction::SouthEast => (bitboard.0 >> 7) & !FILE_A,
        })
    }
}

impl fmt::Debug for Bitboard {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for rank in (0..8).map(Rank::new).rev() {
            for file in (0..8).map(File::new) {
                let sq = Square::from_coords(file, rank);
                f.write_char(if self.contains(sq) { '1' } else { '.' })?;
                f.write_char(if file < File::H { ' ' } else { '\n' })?;
            }
        }

        Ok(())
    }
}

impl fmt::UpperHex for Bitboard {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::UpperHex::fmt(&self.0, f)
    }
}

impl fmt::LowerHex for Bitboard {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::LowerHex::fmt(&self.0, f)
    }
}

impl fmt::Octal for Bitboard {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Octal::fmt(&self.0, f)
    }
}

impl fmt::Binary for Bitboard {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Binary::fmt(&self.0, f)
    }
}

impl From<Square> for Bitboard {
    #[inline]
    fn from(sq: Square) -> Bitboard {
        Bitboard::from_square(sq)
    }
}

impl From<Rank> for Bitboard {
    #[inline]
    fn from(rank: Rank) -> Bitboard {
        Bitboard::from_rank(rank)
    }
}

impl From<File> for Bitboard {
    #[inline]
    fn from(file: File) -> Bitboard {
        Bitboard::from_file(file)
    }
}

impl From<u64> for Bitboard {
    #[inline]
    fn from(bb: u64) -> Bitboard {
        Bitboard(bb)
    }
}

impl From<Bitboard> for u64 {
    #[inline]
    fn from(bb: Bitboard) -> u64 {
        bb.0
    }
}

impl<T> ops::BitAnd<T> for Bitboard
where
    T: Into<Bitboard>,
{
    type Output = Bitboard;

    #[inline]
    fn bitand(self, rhs: T) -> Bitboard {
        let Bitboard(rhs) = rhs.into();
        Bitboard(self.0 & rhs)
    }
}

impl<T> ops::BitAndAssign<T> for Bitboard
where
    T: Into<Bitboard>,
{
    #[inline]
    fn bitand_assign(&mut self, rhs: T) {
        let Bitboard(rhs) = rhs.into();
        self.0 &= rhs;
    }
}

impl<T> ops::BitOr<T> for Bitboard
where
    T: Into<Bitboard>,
{
    type Output = Bitboard;

    #[inline]
    fn bitor(self, rhs: T) -> Bitboard {
        let Bitboard(rhs) = rhs.into();
        Bitboard(self.0 | rhs)
    }
}

impl<T> ops::BitOrAssign<T> for Bitboard
where
    T: Into<Bitboard>,
{
    #[inline]
    fn bitor_assign(&mut self, rhs: T) {
        let Bitboard(rhs) = rhs.into();
        self.0 |= rhs;
    }
}

impl<T> ops::BitXor<T> for Bitboard
where
    T: Into<Bitboard>,
{
    type Output = Bitboard;

    #[inline]
    fn bitxor(self, rhs: T) -> Bitboard {
        let Bitboard(rhs) = rhs.into();
        Bitboard(self.0 ^ rhs)
    }
}

impl<T> ops::BitXorAssign<T> for Bitboard
where
    T: Into<Bitboard>,
{
    #[inline]
    fn bitxor_assign(&mut self, rhs: T) {
        let Bitboard(rhs) = rhs.into();
        self.0 ^= rhs;
    }
}

impl ops::Not for Bitboard {
    type Output = Bitboard;

    #[inline]
    fn not(self) -> Bitboard {
        Bitboard(!self.0)
    }
}

impl FromIterator<Square> for Bitboard {
    fn from_iter<T>(iter: T) -> Bitboard
    where
        T: IntoIterator<Item = Square>,
    {
        let mut result = Bitboard(0);
        result.extend(iter);
        result
    }
}

impl Extend<Square> for Bitboard {
    fn extend<T: IntoIterator<Item = Square>>(&mut self, iter: T) {
        for square in iter {
            self.add(square);
        }
    }
}

impl IntoIterator for Bitboard {
    type Item = Square;
    type IntoIter = IntoIter;

    #[inline]
    fn into_iter(self) -> IntoIter {
        IntoIter(self)
    }
}

#[cfg(feature = "bincode")]
impl bincode::Encode for Bitboard {
    fn encode<E: bincode::enc::Encoder>(
        &self,
        encoder: &mut E,
    ) -> Result<(), bincode::error::EncodeError> {
        self.0.to_le_bytes().encode(encoder)
    }
}

#[cfg(feature = "bincode")]
impl<Config> bincode::Decode<Config> for Bitboard {
    fn decode<D: bincode::de::Decoder>(
        decoder: &mut D,
    ) -> Result<Self, bincode::error::DecodeError> {
        let bytes = <[u8; 8]>::decode(decoder)?;
        Ok(Bitboard(u64::from_le_bytes(bytes)))
    }
}

#[cfg(feature = "bincode")]
bincode::impl_borrow_decode!(Bitboard);

/// Before Zen 3, AMD (and Hygon) CPUs with BMI2 implement `pdep` in microcode,
/// which is much slower than the fallback.
#[cfg(all(feature = "std", target_arch = "x86_64", target_feature = "bmi2"))]
#[inline]
fn has_fast_pdep() -> bool {
    use core::arch::x86_64::__cpuid;

    static FAST: std::sync::OnceLock<bool> = std::sync::OnceLock::new();

    *FAST.get_or_init(|| {
        let vendor = __cpuid(0);
        let mut name = [0; 12];
        name[..4].copy_from_slice(&vendor.ebx.to_le_bytes());
        name[4..8].copy_from_slice(&vendor.edx.to_le_bytes());
        name[8..].copy_from_slice(&vendor.ecx.to_le_bytes());

        let info = __cpuid(1).eax;
        let family = ((info >> 8) & 0xf) + ((info >> 20) & 0xff);

        match &name {
            b"AuthenticAMD" => family >= 0x19,
            b"HygonGenuine" => false,
            _ => true,
        }
    })
}

#[inline]
#[allow(dead_code)] // Depending on target
const fn nth_popcount(mask: u64, n: usize) -> Option<u32> {
    if n >= mask.count_ones() as usize {
        return None;
    }

    #[inline]
    const fn at_most(mask: u64, t: u32, n: u32) -> u32 {
        ((mask & ((1 << t) - 1)).count_ones() <= n) as u32
    }

    let n = n as u32;
    let mut p = 16 * (at_most(mask, 16, n) + at_most(mask, 32, n) + at_most(mask, 48, n));
    p += 4 * (at_most(mask, p + 4, n) + at_most(mask, p + 8, n) + at_most(mask, p + 12, n));
    p += at_most(mask, p + 1, n) + at_most(mask, p + 2, n) + at_most(mask, p + 3, n);
    Some(p)
}

#[inline]
#[allow(dead_code)] // Depending on target
const fn nth_broadword(mask: u64, n: usize) -> Option<u32> {
    const L8: u64 = 0x0101_0101_0101_0101; // Low bit of every byte
    const H8: u64 = 0x8080_8080_8080_8080; // Top bit of every byte

    let mut s = mask - ((mask >> 1) & 0x5555_5555_5555_5555);
    s = (s & 0x3333_3333_3333_3333) + ((s >> 2) & 0x3333_3333_3333_3333);
    s = (s + (s >> 4)) & 0x0f0f_0f0f_0f0f_0f0f;
    let p = s.wrapping_mul(L8); // Prefix sums, total in top byte

    if n as u64 >= p >> 56 {
        return None;
    }
    let n = n as u32;

    // The first byte where the top bit is absent contains the n-th square.
    let le = (((n as u64) * L8) | H8) - p;
    let j = ((le & H8) >> 7).wrapping_mul(L8) >> 56;
    let shift = 8 * j as u32;

    let before = ((p << 8) >> shift) as u32 & 0xff;
    let r = n - before;

    let b = (mask >> shift) & 0xff;
    let t = (b * L8) & 0x8040_2010_0804_0201;
    let t = ((t + 0x7f7f_7f7f_7f7f_7f7f) & H8) >> 7;
    let q = t.wrapping_mul(L8);
    let le = (((r as u64) * L8) | H8) - q;
    let k = ((le & H8) >> 7).wrapping_mul(L8) >> 56;

    Some(shift + k as u32)
}

/// Iterator over the squares of a [`Bitboard`].
#[derive(Debug, Default, Clone)]
pub struct IntoIter(Bitboard);

impl Iterator for IntoIter {
    type Item = Square;

    #[inline]
    fn next(&mut self) -> Option<Square> {
        self.0.pop_front()
    }

    #[inline]
    fn count(self) -> usize {
        self.0.count()
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.0.count();
        (len, Some(len))
    }

    #[inline]
    fn last(self) -> Option<Square> {
        self.0.last()
    }

    #[inline]
    fn nth(&mut self, n: usize) -> Option<Square> {
        let square = self.0.nth(n);
        self.0 = match square {
            // Discard the returned square and all squares before it.
            Some(square) => Bitboard(self.0.0 & !(2_u64 << u32::from(square)).wrapping_sub(1)),
            None => Bitboard::EMPTY,
        };
        square
    }

    #[inline]
    fn fold<B, F>(self, init: B, mut f: F) -> B
    where
        F: FnMut(B, Square) -> B,
    {
        let mut accum = init;
        let Bitboard(mut mask) = self.0;
        while mask != 0 {
            accum = f(accum, Square::new(mask.trailing_zeros()));
            mask = mask & mask.wrapping_sub(1);
        }
        accum
    }
}

impl ExactSizeIterator for IntoIter {
    #[inline]
    fn len(&self) -> usize {
        self.0.count()
    }
}

impl DoubleEndedIterator for IntoIter {
    #[inline]
    fn next_back(&mut self) -> Option<Square> {
        self.0.pop_back()
    }

    #[inline]
    fn nth_back(&mut self, n: usize) -> Option<Square> {
        // Wraps to an index >= count if n >= count, so nth() returns None.
        let square = self.0.nth(self.0.count().wrapping_sub(n).wrapping_sub(1));
        self.0 = match square {
            // Discard the returned square and all squares after it.
            Some(square) => Bitboard(self.0.0 & ((1_u64 << u32::from(square)) - 1)),
            None => Bitboard::EMPTY,
        };
        square
    }
}

impl FusedIterator for IntoIter {}

/// Iterator over the subsets of a [`Bitboard`].
///
/// See [`Bitboard::carry_rippler()`].
#[derive(Debug, Clone)]
pub struct CarryRippler {
    bb: u64,
    subset: u64,
    first: bool,
}

impl Iterator for CarryRippler {
    type Item = Bitboard;

    #[inline]
    fn next(&mut self) -> Option<Bitboard> {
        let subset = self.subset;
        if subset != 0 || self.first {
            self.first = false;
            self.subset = self.subset.wrapping_sub(self.bb) & self.bb;
            Some(Bitboard(subset))
        } else {
            None
        }
    }

    #[inline]
    fn last(self) -> Option<Bitboard> {
        if self.subset != 0 || self.first {
            Some(Bitboard(self.bb))
        } else {
            None
        }
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        (0, 1_usize.checked_shl(self.bb.count_ones()))
    }
}

impl FusedIterator for CarryRippler {}

#[cfg(test)]
mod tests {
    #[cfg(feature = "alloc")]
    use alloc::format;

    use arrayvec::ArrayVec;

    use super::*;

    #[test]
    fn test_more_than_one() {
        assert!(!Bitboard(0).more_than_one());
        assert!(!Bitboard(1).more_than_one());
        assert!(!Bitboard(2).more_than_one());
        assert!(Bitboard(3).more_than_one());
        assert!(Bitboard::FULL.more_than_one());
    }

    #[test]
    fn test_first() {
        assert_eq!(Bitboard::from_square(Square::A1).first(), Some(Square::A1));
        assert_eq!(Bitboard::from_square(Square::D2).first(), Some(Square::D2));
        assert_eq!(Bitboard(0).first(), None);
    }

    #[test]
    fn test_last() {
        assert_eq!(Bitboard::from_square(Square::A1).last(), Some(Square::A1));
        assert_eq!(
            Bitboard(0).with(Square::A1).with(Square::H1).last(),
            Some(Square::H1)
        );
        assert_eq!(Bitboard(0).last(), None);
    }

    #[test]
    fn test_nth() {
        assert_eq!(Bitboard::EMPTY.nth(0), None);
        assert_eq!(Bitboard::FULL.nth(0), Some(Square::A1));
        assert_eq!(Bitboard::FULL.nth(63), Some(Square::H8));
        assert_eq!(Bitboard::FULL.nth(64), None);
        assert_eq!(Bitboard::FULL.nth(usize::MAX), None);
        assert_eq!(Bitboard::CORNERS.nth(3), Some(Square::H8));
    }

    #[test]
    #[cfg_attr(miri, ignore)]
    #[allow(clippy::iter_nth)] // Comparing iterators
    fn test_nth_model() {
        let mut state = 0x9e37_79b9_7f4a_7c15_u64;
        for i in 0..10_000 {
            let mut mask = u64::MAX;
            for _ in 0..1 + i % 4 {
                state ^= state << 13;
                state ^= state >> 7;
                state ^= state << 17;
                mask &= state;
            }
            let bb = Bitboard(mask);
            let model = ArrayVec::<Square, 64>::from_iter(bb);

            for n in (0..=64).chain([128, usize::MAX]) {
                let expected = model.get(n).copied();
                assert_eq!(bb.nth(n), expected, "{bb:?} nth {n}");
                assert_eq!(nth_popcount(mask, n), expected.map(u32::from));
                assert_eq!(nth_broadword(mask, n), expected.map(u32::from));

                assert_eq!(model.iter().nth(n).copied(), bb.into_iter().nth(n));
                assert_eq!(
                    model.iter().nth_back(n).copied(),
                    bb.into_iter().nth_back(n)
                );
            }
        }
    }

    #[test]
    #[allow(clippy::iter_nth_zero)]
    fn test_into_iter_nth() {
        let bb = Bitboard(0x8000_0000_0012_0401); // A1, C2, B3, E3, H8
        let mut iter = bb.into_iter();
        assert_eq!(iter.nth(1), Some(Square::C2));
        assert_eq!(iter.next(), Some(Square::B3));
        assert_eq!(iter.nth(1), Some(Square::H8));
        assert_eq!(iter.next(), None);

        let mut iter = bb.into_iter();
        assert_eq!(iter.nth(5), None);
        assert_eq!(iter.next(), None);

        let mut iter = bb.into_iter();
        assert_eq!(iter.nth_back(1), Some(Square::E3));
        assert_eq!(iter.next_back(), Some(Square::B3));
        assert_eq!(iter.nth(0), Some(Square::A1));
        assert_eq!(iter.nth_back(0), Some(Square::C2));
        assert_eq!(iter.nth_back(0), None);
        assert_eq!(iter.next(), None);

        let mut iter = bb.into_iter();
        assert_eq!(iter.nth_back(5), None);
        assert_eq!(iter.next_back(), None);

        assert_eq!(bb.into_iter().nth_back(usize::MAX), None);
        assert_eq!(bb.into_iter().nth_back(usize::MAX - 1), None);
        assert_eq!(Bitboard::EMPTY.into_iter().nth_back(0), None);
    }

    #[test]
    fn test_isolate_first() {
        assert_eq!(
            Bitboard::from(Rank::Second).isolate_first(),
            Bitboard::from_square(Square::A2)
        );
        assert_eq!(Bitboard(0).isolate_first(), Bitboard(0));
    }

    #[test]
    fn test_isolate_last() {
        assert_eq!(
            Bitboard::from(File::C).isolate_last(),
            Bitboard::from_square(Square::C8)
        );
        assert_eq!(Bitboard(0).isolate_last(), Bitboard(0));
    }

    #[test]
    fn test_is_empty() {
        assert!(Bitboard(0).is_empty());
        assert!(!Bitboard(1).is_empty());
    }

    #[test]
    fn test_rank() {
        assert_eq!(Bitboard::from_rank(Rank::Fourth), Bitboard(0xff00_0000));
    }

    #[test]
    fn test_edges() {
        assert_eq!(Bitboard::SIDES | Bitboard::BACKRANKS, Bitboard::EDGES);
        assert_eq!(
            Bitboard::SIDES ^ Bitboard::BACKRANKS ^ Bitboard::CORNERS,
            Bitboard::EDGES
        );
    }

    #[test]
    fn test_from_iter() {
        assert_eq!(Bitboard::from_iter(None), Bitboard(0));
        assert_eq!(
            Bitboard::from_iter(Some(Square::D2)),
            Bitboard::from_square(Square::D2)
        );
    }

    #[cfg(feature = "alloc")]
    #[test]
    fn test_upper_hex() {
        assert_eq!(format!("{:#0X}", Bitboard(42)), format!("{:#0X}", 42));
    }

    #[cfg(feature = "alloc")]
    #[test]
    fn test_lower_hex() {
        assert_eq!(format!("{:#0x}", Bitboard(42)), format!("{:#0x}", 42));
    }

    #[cfg(feature = "alloc")]
    #[test]
    fn test_octal() {
        assert_eq!(format!("{:#0o}", Bitboard(42)), format!("{:#0o}", 42));
    }

    #[cfg(feature = "alloc")]
    #[test]
    fn test_binary() {
        assert_eq!(format!("{:#0b}", Bitboard(42)), format!("{:#0b}", 42));
    }

    #[cfg(feature = "bincode")]
    #[test]
    fn test_bincode() {
        let bitboard = Bitboard(0x1e22_2212_0e0a_1222);

        let mut buffer = [0; 8];
        let config = bincode::config::standard();
        let n = bincode::encode_into_slice(bitboard, &mut buffer, config).unwrap();
        assert_eq!(n, 8);

        let (decoded, n): (Bitboard, usize) = bincode::decode_from_slice(&buffer, config).unwrap();
        assert_eq!((bitboard, 8), (decoded, n));
    }
}
