//! Schedule v2's input and result charges as `docs/specs/jlvm.md` section 7 states them: the reference generates the
//! line from its own constants (`IoChargesSuite.scala`), so Rust's agree with it and with the spec.

#![allow(clippy::panic, reason = "tests fail by panicking")]

use dilf4s_jlvm::{Gas, IoCharges};

const BEGIN: &str = "<!-- io-charges: generated from IoCharges.V2 by IoChargesGen; do not edit -->";
const END: &str = "<!-- io-charges: end -->";

fn render(io: &IoCharges) -> String {
    let rates = [
        ("programByte", io.program_byte),
        ("dataByte", io.data_byte),
        ("inputRationalLimbs2", io.input_rational_limbs2),
        ("literalExponent", io.literal_exponent),
        ("resultByte", io.result_byte),
    ];
    let line = rates.iter().map(|(k, g)| format!("`{k}` {}", g.value())).collect::<Vec<_>>().join(", ");
    [
        BEGIN.to_owned(),
        String::new(),
        format!("Schedule v2, inputs and results (provisional): {line}."),
        String::new(),
        END.to_owned(),
    ]
    .join("\n")
}

#[test]
fn the_specs_input_and_result_charges_are_these() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/../../../docs/specs/jlvm.md");
    let spec = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{path}: {e}"));
    let (Some(b), Some(e)) = (spec.find(BEGIN), spec.find(END)) else { panic!("{path} has no io-charges markers") };
    let block = spec.get(b..e.saturating_add(END.len())).unwrap_or_default();
    assert_eq!(block, render(&IoCharges::V2), "the spec's io-charges block and the Rust constants disagree");
}

#[test]
fn a_program_and_the_data_pay_per_byte_each_at_its_own_rate() {
    assert_eq!(IoCharges::V2.program(0), Gas::ZERO);
    assert_eq!(IoCharges::V2.program(4096), Gas::new(208 * 4096));
    assert_eq!(IoCharges::V2.program(u64::MAX), Gas::MAX);
    assert_eq!(IoCharges::V2.data(0), Gas::ZERO);
    assert_eq!(IoCharges::V2.data(4096), Gas::new(49 * 4096));
    assert_eq!(IoCharges::V2.data(u64::MAX), Gas::MAX);
}

#[test]
fn a_rational_pays_per_squared_limb_from_its_parts_lengths() {
    // a maximal rational: two 33,219-bit parts, 4,153 bytes each, 519 limbs each
    assert_eq!(IoCharges::V2.rational(4153, 4153), Gas::new(3 * 1046 * 1046));
    assert_eq!(IoCharges::V2.rational(1, 7), Gas::new(3 * 64));
    assert_eq!(IoCharges::V2.rational(8, 0), Gas::new(3 * 81));
    assert_eq!(IoCharges::V2.rational(u64::MAX, u64::MAX), Gas::MAX);
}

#[test]
fn literals_pay_per_unit_of_exponent() {
    assert_eq!(IoCharges::V2.exponents(503 * 9999), Gas::new(6 * 503 * 9999));
    assert_eq!(IoCharges::V2.exponents(u64::MAX), Gas::MAX);
}

#[test]
fn a_result_pays_per_byte_of_its_encoding() {
    assert_eq!(IoCharges::V2.result(1), Gas::new(44));
    assert_eq!(IoCharges::V2.result(165_000_000), Gas::new(44 * 165_000_000));
    assert_eq!(IoCharges::V2.result(u64::MAX), Gas::MAX);
}
