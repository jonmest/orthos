fn require_field<T>(value: Option<T>, field: &str, errors: &mut Vec<RestoreError>) -> Option<T> {
    match value {
        Some(v) => Some(v),
        None => {
            errors.push(RestoreError::MissingField { field: String::from(field) });
            None
        }
    }
}
