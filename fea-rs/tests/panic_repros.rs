use std::{path::Path, sync::Arc};

use fea_rs::parse::{SourceLoadError, SourceResolver};

#[test]
#[should_panic]
fn offset_for_line_number_zero_underflows() {
    let text: Arc<str> = "hello\nworld\n".into();
    let resolver = move |_path: &Path| -> Result<Arc<str>, SourceLoadError> { Ok(text.clone()) };
    let src = resolver.resolve(Path::new("test.fea")).unwrap();
    let _ = src.offset_for_line_number(0);
}

#[test]
#[should_panic]
fn offset_for_line_number_out_of_bounds() {
    let text: Arc<str> = "hello\nworld\n".into();
    let resolver = move |_path: &Path| -> Result<Arc<str>, SourceLoadError> { Ok(text.clone()) };
    let src = resolver.resolve(Path::new("test.fea")).unwrap();
    let _ = src.offset_for_line_number(99);
}
