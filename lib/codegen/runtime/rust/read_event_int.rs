fn read_event_int(raw: &RawEvent, field: &str, errors: &mut Vec<EventError>) -> Option<i64> {
    match raw.fields.get(field) {
        None => {
            errors.push(EventError::MissingField { field: String::from(field) });
            None
        }
        Some(RawValue::Int(n)) => Some(*n),
        Some(_) => {
            errors.push(EventError::BadField { field: String::from(field), expected: "Int" });
            None
        }
    }
}
