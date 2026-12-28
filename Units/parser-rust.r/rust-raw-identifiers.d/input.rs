pub fn r#match(needle: &str) -> bool {
    let pattern = r#"fn hidden() {}"#;
    let plain = r"\";
    needle == pattern || needle == plain
}

pub struct Token {
    r#type: u8,
    raw: u8,
}

mod r#try {
    pub fn inner() {}
}

fn last() {}
