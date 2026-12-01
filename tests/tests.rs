use svg_hush::*;

#[test]
fn whole_file() {
    let test = std::fs::read("tests/test.xml").unwrap();
    let expected = std::fs::read_to_string("tests/filtered.xml").unwrap();
    let mut f = Filter::new();
    f.set_data_url_filter(data_url_filter::allow_standard_images);
    let mut out = Vec::new();
    f.filter(&mut test.as_slice(), &mut out).unwrap();
    // cargo run -- tests/test.xml  > tests/filtered.xml
    assert_eq!(std::str::from_utf8(&out).unwrap(), expected);
}

#[test]
fn ns() {
    let svg = r##"<?xml version="1.0" encoding="UTF-8" standalone="no"?>
    <svg xmlns="http://www.w3.org/2000/svg" xmlns:svg="http://www.w3.org/2000/svg" xmlns:vector="http://www.w3.org/2000/svg">
        <rect height="300" width="300"/>
        <svg:rect height="200" width="200">
            <title>Test</title>
        </svg:rect>
        <vector:rect height="100" width="100"/>
        <svg:text xml:space="preserve">  Hallo World  </svg:text>
    </svg>
    "##;

    let f = Filter::new();
    let mut out = Vec::new();
    let mut out2 = Vec::new();
    f.filter(&mut svg.as_bytes(), &mut out).unwrap();
    f.filter(&mut out.as_slice(), &mut out2).unwrap();
    assert_eq!(&out, &out2);
}

#[test]
fn indentation_can_be_disabled() {
    let depth = 2_000;
    let svg = format!(
        r#"<svg xmlns="http://www.w3.org/2000/svg">{}<rect width="1" height="1"/>{}</svg>"#,
        "<g>".repeat(depth),
        "</g>".repeat(depth)
    );

    let mut indented = Vec::new();
    Filter::new().filter(svg.as_bytes(), &mut indented).unwrap();

    let mut compact = Filter::new();
    compact.set_indentation(false);
    let mut flat = Vec::new();
    compact.filter(svg.as_bytes(), &mut flat).unwrap();

    // Without indentation the output stays close to the input size, while the
    // indented output grows with the square of the nesting depth.
    assert!(flat.len() < 2 * svg.len(), "flat {} vs input {}", flat.len(), svg.len());
    assert!(indented.len() > 20 * flat.len(), "indented {} vs flat {}", indented.len(), flat.len());
}
