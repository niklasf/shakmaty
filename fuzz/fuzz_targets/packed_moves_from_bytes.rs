#![no_main]

use arbitrary::Arbitrary;
use libfuzzer_sys::fuzz_target;
use shakmaty::{Position, packed::PackedMovesDecoder, variant::VariantPosition};

#[derive(Debug, Arbitrary)]
struct Data<'a> {
    pos: VariantPosition,
    bytes: &'a [u8],
}

fuzz_target!(|data: Data| {
    let Ok(mut decoder) = PackedMovesDecoder::new(data.bytes) else {
        return;
    };
    let mut pos = data.pos;
    while let Ok(Some(m)) = decoder.decode_next(&pos) {
        let Ok(after) = pos.play(m) else {
            return;
        };
        pos = after;
    }
});
