/// Why `parse_event` refuses raw input.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EventError {
    UnknownEvent { tag: String },
    MissingField { field: String },
    BadField { field: String, expected: &'static str },
    UnknownEnum { field: String, enum_name: &'static str, value: String },
    UnknownState { field: String, value: String },
}

/// A raw untyped value passed to `parse_event`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RawValue {
    Int(i64),
    Bool(bool),
    String(String),
    List(Vec<RawValue>),
    Map(Vec<(RawValue, RawValue)>),
}

/// A raw untyped event passed to `parse_event`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RawEvent {
    pub tag: String,
    pub fields: std::collections::BTreeMap<String, RawValue>,
}
