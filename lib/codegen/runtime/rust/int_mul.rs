fn int_mul(a: i64, b: i64) -> i64 {
    a.checked_mul(b).expect("orthos: Int overflow in multiplication (exceeds i64)")
}
