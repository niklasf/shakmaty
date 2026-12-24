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
    loop {
        let unchecked = decoder.clone().decode_next_unchecked(&pos);
        let checked = decoder.decode_next(&pos);
        match unchecked {
            Ok(Some(m)) if pos.is_legal(m) => {
                assert_eq!(checked.expect("legal"), Some(m));
                pos.play_unchecked(m);
            }
            Ok(None) => {
                assert_eq!(checked.expect("at end"), None);
                return;
            }
            Ok(Some(_)) | Err(_) => {
                assert!(checked.is_err());
                return;
            }
        }
    }
});
