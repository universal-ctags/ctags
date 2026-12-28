fn path() -> String {
    let separator = "\\";
    separator.to_string()
}

fn quoted() {
    let both = "\\\"";
    println!("{}\\", both);
}

const AFTER: &str = "a\\";

fn last() {}
