fn read_event_bool(raw: &RawEvent, field: &str, errors: &mut Vec<EventError>) -> Option<bool> {
    match raw.fields.get(field) {
        None => {
            errors.push(EventError::MissingField { field: String::from(field) });
            None
        }
        Some(RawValue::Bool(b)) => Some(*b),
        Some(_) => {
            errors.push(EventError::BadField { field: String::from(field), expected: "Bool" });
            None
        }
    }
}
