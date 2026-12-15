fn read_event_string(raw: &RawEvent, field: &str, errors: &mut Vec<EventError>) -> Option<String> {
    match raw.fields.get(field) {
        None => {
            errors.push(EventError::MissingField { field: String::from(field) });
            None
        }
        Some(RawValue::String(s)) => Some(s.clone()),
        Some(_) => {
            errors.push(EventError::BadField { field: String::from(field), expected: "String" });
            None
        }
    }
}
