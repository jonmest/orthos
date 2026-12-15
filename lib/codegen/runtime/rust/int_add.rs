fn int_add(a: i64, b: i64) -> i64 {
    a.checked_add(b).expect("orthos: Int overflow in addition (exceeds i64)")
}
