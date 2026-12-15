fn int_sub(a: i64, b: i64) -> i64 {
    a.checked_sub(b).expect("orthos: Int overflow in subtraction (exceeds i64)")
}
