fn int_mod(a: i64, b: i64) -> i64 {
    a.checked_rem_euclid(b).expect("orthos: Int overflow or divide-by-zero in modulo")
}
