#![no_main]

use arbitrary::Arbitrary;
use libfuzzer_sys::fuzz_target;
use shakmaty::{Position, packed::PackedMoves, variant::VariantPosition};

#[derive(Debug, Arbitrary)]
struct Data {
    pos: VariantPosition,
    choices: Vec<u8>,
}

fuzz_target!(|data: Data| {
    let mut pos = data.pos.clone();
    let mut moves = Vec::new();
    for choice in data.choices {
        let legals = pos.legal_moves();
        if legals.is_empty() {
            break;
        }
        let m = legals[usize::from(choice) % legals.len()];
        pos.play_unchecked(m);
        moves.push(m);
    }

    let packed = PackedMoves::encode_and_play(&mut data.pos.clone(), moves.iter().copied());

    let mut pos = data.pos;
    let mut decoder = packed.decode();
    for m in moves {
        assert_eq!(decoder.decode_next(&pos).expect("valid"), Some(m));
        pos.play_unchecked(m);
    }
    assert_eq!(decoder.decode_next(&pos).expect("valid"), None);
});
