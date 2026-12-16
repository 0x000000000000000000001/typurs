pub fn check(label: &str, ok: bool) {
    assert!(ok, "scanner test failed: {label}");
}

pub fn repeated(n: usize) -> String {
    "x".repeat(n)
}
