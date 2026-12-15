fn int_div(a: i64, b: i64) -> i64 {
    a.checked_div_euclid(b).expect("orthos: Int overflow or divide-by-zero in division")
}
