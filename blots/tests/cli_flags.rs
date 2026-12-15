use std::fs;
use std::io::Write;
use std::process::{Command, Stdio};
use tempfile::NamedTempFile;

fn run_blots(args: &[&str], stdin: Option<&str>) -> (String, String, bool) {
    let mut cmd = Command::new("cargo");
    cmd.args(["run", "-p", "blots", "--"]);
    cmd.args(args);

    if stdin.is_some() {
        cmd.stdin(Stdio::piped());
    }

    cmd.stdout(Stdio::piped());
    cmd.stderr(Stdio::piped());

    let mut child = cmd.spawn().expect("Failed to spawn blots process");

    if let Some(input) = stdin {
        let mut stdin = child.stdin.take().expect("Failed to open stdin");
        stdin
            .write_all(input.as_bytes())
            .expect("Failed to write to stdin");
    }

    let output = child.wait_with_output().expect("Failed to read output");

    (
        String::from_utf8_lossy(&output.stdout).to_string(),
        String::from_utf8_lossy(&output.stderr).to_string(),
        output.status.success(),
    )
}

#[test]
fn test_evaluate_flag() {
    // Test basic -e flag with Blots code from stdin
    let (stdout, _, success) = run_blots(&["-e"], Some("output result = 42"));

    assert!(success);
    assert_eq!(stdout.trim(), r#"{"result":42.0}"#);
}

#[test]
fn test_evaluate_flag_with_expression() {
    // Test -e flag with more complex expression
    let (stdout, stderr, success) =
        run_blots(&["-e"], Some("x = 10\ny = 20\noutput total = x + y"));

    if !success {
        eprintln!("stderr: {}", stderr);
        eprintln!("stdout: {}", stdout);
    }

    assert!(success);
    assert_eq!(stdout.trim(), r#"{"total":30.0}"#);
}

#[test]
fn test_evaluate_flag_with_inputs() {
    // Test -e flag combined with -i flag
    let (stdout, _, success) = run_blots(
        &["-e", "-i", r#"{"x": 5, "y": 10}"#],
        Some("output result = inputs.x + inputs.y"),
    );

    assert!(success);
    assert_eq!(stdout.trim(), r#"{"result":15.0}"#);
}

#[test]
fn test_inputs_flag_with_file() {
    // Create a test file
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output x = inputs.x ?? 0\noutput y = inputs.y ?? 0").unwrap();

    // Test -i flag with file
    let (stdout, _, success) = run_blots(
        &[file.path().to_str().unwrap(), "-i", r#"{"x": 10, "y": 20}"#],
        None,
    );

    assert!(success);
    assert_eq!(stdout.trim(), r#"{"x":10.0,"y":20.0}"#);
}

#[test]
fn test_inputs_flag_merge() {
    // Create a test file
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output outputs = inputs").unwrap();

    // Test merging piped inputs with -i flag inputs
    let (stdout, _, success) = run_blots(
        &[
            file.path().to_str().unwrap(),
            "-i",
            r#"{"y": 100, "z": 300}"#,
        ],
        Some(r#"{"x": 1, "y": 2}"#),
    );

    assert!(success);
    // -i flag should override piped inputs for "y"
    assert!(stdout.contains(r#""x":1.0"#));
    assert!(stdout.contains(r#""y":100.0"#));
    assert!(stdout.contains(r#""z":300.0"#));
}

#[test]
fn test_output_flag() {
    // Create a test file
    let mut source_file = NamedTempFile::new().unwrap();
    writeln!(source_file, "output result = 42\noutput message = \"test\"").unwrap();

    // Create temp output file path
    let output_file = NamedTempFile::new().unwrap();
    let output_path = output_file.path();

    // Test -o flag
    let (stdout, stderr, success) = run_blots(
        &[
            source_file.path().to_str().unwrap(),
            "-o",
            output_path.to_str().unwrap(),
        ],
        None,
    );

    assert!(success);
    assert!(stdout.is_empty()); // Should not print to stdout
    assert!(stderr.contains("Output saved to"));

    // Check the output file contents
    let contents = fs::read_to_string(output_path).unwrap();
    assert_eq!(contents, r#"{"result":42.0,"message":"test"}"#);
}

#[test]
fn test_output_flag_with_evaluate() {
    // Create temp output file path
    let output_file = NamedTempFile::new().unwrap();
    let output_path = output_file.path();

    // Test -e with -o flag
    let (stdout, stderr, success) = run_blots(
        &["-e", "-o", output_path.to_str().unwrap()],
        Some("output x = 100"),
    );

    assert!(success);
    assert!(stdout.is_empty()); // Should not print to stdout
    assert!(stderr.contains("Output saved to"));

    // Check the output file contents
    let contents = fs::read_to_string(output_path).unwrap();
    assert_eq!(contents, r#"{"x":100.0}"#);
}

#[test]
fn test_combined_flags() {
    // Create a test file
    let mut source_file = NamedTempFile::new().unwrap();
    writeln!(source_file, "output result = inputs.x * 2").unwrap();

    // Create temp output file path
    let output_file = NamedTempFile::new().unwrap();
    let output_path = output_file.path();

    // Test all flags together
    let (stdout, stderr, success) = run_blots(
        &[
            source_file.path().to_str().unwrap(),
            "-i",
            r#"{"x": 21}"#,
            "-o",
            output_path.to_str().unwrap(),
        ],
        None,
    );

    assert!(success);
    assert!(stdout.is_empty());
    assert!(stderr.contains("Output saved to"));

    // Check the output file contents
    let contents = fs::read_to_string(output_path).unwrap();
    assert_eq!(contents, r#"{"result":42.0}"#);
}

#[test]
fn test_invalid_json_input() {
    // Create a test file
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output x = 1").unwrap();

    // Test with invalid JSON in -i flag
    let (_, stderr, success) = run_blots(
        &[file.path().to_str().unwrap(), "-i", "not valid json"],
        None,
    );

    assert!(!success);
    assert!(stderr.contains("[input error]"));
}

#[test]
fn test_invalid_json_stdin() {
    // Create a test file
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output x = 1").unwrap();

    // Test with invalid JSON from stdin
    let (_, stderr, success) = run_blots(&[file.path().to_str().unwrap()], Some("not valid json"));

    assert!(!success);
    assert!(stderr.contains("[input error]"));
}

#[test]
fn test_evaluate_without_stdin() {
    // Test -e flag without piped input
    // When stdin is not provided but also not a terminal (as in tests),
    // it will read empty input and parse it as empty program
    let (stdout, _, success) = run_blots(
        &["-e"],
        Some(""), // Empty stdin
    );

    assert!(success);
    assert_eq!(stdout.trim(), "{}"); // Empty program produces empty output
}

#[test]
fn test_empty_outputs() {
    // Test file with no outputs
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "x = 10\ny = 20").unwrap();

    let (stdout, _, success) = run_blots(&[file.path().to_str().unwrap()], None);

    assert!(success);
    assert_eq!(stdout.trim(), "{}");
}

#[test]
fn test_output_with_nullish_coalescing() {
    // Test ?? operator with inputs
    let mut file = NamedTempFile::new().unwrap();
    writeln!(
        file,
        "output x = inputs.x ?? 42\noutput y = inputs.y ?? \"default\""
    )
    .unwrap();

    // Test with partial inputs
    let (stdout, _, success) =
        run_blots(&[file.path().to_str().unwrap(), "-i", r#"{"x": 10}"#], None);

    assert!(success);
    assert!(stdout.contains(r#""x":10.0"#));
    assert!(stdout.contains(r#""y":"default""#));
}

#[test]
fn test_multiple_inputs_flags() {
    // Test multiple -i flags merging together
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output outputs = inputs").unwrap();

    // Test with multiple -i flags
    let (stdout, _, success) = run_blots(
        &[
            file.path().to_str().unwrap(),
            "-i",
            r#"{"x": 5}"#,
            "-i",
            r#"{"y": 10}"#,
            "-i",
            r#"{"x": 20, "z": 30}"#,
        ],
        None,
    );

    assert!(success);
    // Later -i flags should override earlier ones for same keys
    assert!(stdout.contains(r#""x":20.0"#));
    assert!(stdout.contains(r#""y":10.0"#));
    assert!(stdout.contains(r#""z":30.0"#));
}

#[test]
fn test_multiple_inputs_unnamed_values() {
    // Test multiple unnamed values (arrays, primitives) get unique keys
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output outputs = inputs").unwrap();

    // Test with multiple unnamed inputs
    let (stdout, _, success) = run_blots(
        &[
            file.path().to_str().unwrap(),
            "-i",
            "[1, 2, 3]",
            "-i",
            "[4, 5, 6]",
            "-i",
            "42",
        ],
        None,
    );

    assert!(success);
    // First unnamed gets "value_1", subsequent ones get "value_2", "value_3", etc.
    assert!(stdout.contains(r#""value_1":[1.0,2.0,3.0]"#));
    assert!(stdout.contains(r#""value_2":[4.0,5.0,6.0]"#));
    assert!(stdout.contains(r#""value_3":42.0"#));
}

#[test]
fn test_mixed_named_and_unnamed_inputs() {
    // Test mixing named (objects) and unnamed inputs
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output outputs = inputs").unwrap();

    // Test with mix of object and non-object inputs
    let (stdout, _, success) = run_blots(
        &[
            file.path().to_str().unwrap(),
            "-i",
            r#"{"x": 10}"#,
            "-i",
            "[1, 2, 3]",
            "-i",
            r#"{"y": 20}"#,
            "-i",
            r#""hello""#,
        ],
        None,
    );

    assert!(success);
    assert!(stdout.contains(r#""x":10.0"#));
    assert!(stdout.contains(r#""y":20.0"#));
    assert!(stdout.contains(r#""value_1":[1.0,2.0,3.0]"#));
    assert!(stdout.contains(r#""value_2":"hello""#));
}

#[test]
fn test_multiple_inputs_with_evaluate_flag() {
    // Test multiple -i flags with --evaluate
    let (stdout, _, success) = run_blots(
        &[
            "-e",
            "-i",
            r#"{"a": 1}"#,
            "-i",
            "[10, 20]",
            "-i",
            r#"{"b": 2}"#,
        ],
        Some("output result = inputs"),
    );

    assert!(success);
    assert!(stdout.contains(r#""a":1.0"#));
    assert!(stdout.contains(r#""b":2.0"#));
    assert!(stdout.contains(r#""value_1":[10.0,20.0]"#));
}

#[test]
fn test_piped_and_multiple_flags_inputs() {
    // Test piped inputs combined with multiple -i flags
    let mut file = NamedTempFile::new().unwrap();
    writeln!(file, "output outputs = inputs").unwrap();

    // Pipe in an array, then add more inputs via flags
    let (stdout, _, success) = run_blots(
        &[
            file.path().to_str().unwrap(),
            "-i",
            r#"{"x": 100}"#,
            "-i",
            "[7, 8, 9]",
        ],
        Some("[1, 2, 3]"),
    );

    assert!(success);
    // Piped array gets "value_1", flag array gets "value_2"
    assert!(stdout.contains(r#""value_1":[1.0,2.0,3.0]"#));
    assert!(stdout.contains(r#""value_2":[7.0,8.0,9.0]"#));
    assert!(stdout.contains(r#""x":100.0"#));
}

fn run_blots_bin(args: &[&str], stdin: Option<&[u8]>) -> (Vec<u8>, Vec<u8>, bool) {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_blots"));
    cmd.args(args);
    cmd.env_remove("NO_COLOR");
    cmd.env_remove("TERM");
    cmd.stdin(if stdin.is_some() {
        Stdio::piped()
    } else {
        Stdio::null()
    });
    cmd.stdout(Stdio::piped());
    cmd.stderr(Stdio::piped());

    let mut child = cmd.spawn().expect("Failed to spawn blots binary");
    if let Some(bytes) = stdin {
        let mut handle = child.stdin.take().expect("Failed to open stdin");
        handle.write_all(bytes).expect("Failed to write stdin");
    }

    let output = child.wait_with_output().expect("Failed to wait on blots");
    (output.stdout, output.stderr, output.status.success())
}

fn encode_utf16(text: &str, bom: [u8; 2], to_bytes: fn(u16) -> [u8; 2]) -> Vec<u8> {
    let mut bytes = Vec::with_capacity(2 + text.len() * 2);
    bytes.extend_from_slice(&bom);
    for unit in text.encode_utf16() {
        bytes.extend_from_slice(&to_bytes(unit));
    }
    bytes
}

#[test]
fn test_utf8_bom_and_repeated_bom_inputs() {
    let (stdout, stderr, success) = run_blots_bin(
        &["output r = inputs.x"],
        Some(b"\xEF\xBB\xBF{\"x\": 7}\r\n"),
    );
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":7.0}"#);

    let (stdout, stderr, success) = run_blots_bin(
        &["output r = inputs.x"],
        Some(b"\xEF\xBB\xBF\xEF\xBB\xBF{\"x\": 9}\r\n"),
    );
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":9.0}"#);

    let (stdout, stderr, success) =
        run_blots_bin(&["-i", "\u{feff}{\"x\": 5}", "output r = inputs.x"], None);
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":5.0}"#);

    let (stdout, stderr, success) = run_blots_bin(&["output r = 1"], Some(b"\xEF\xBB\xBF"));
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":1.0}"#);
}

#[test]
fn test_utf8_bom_and_utf16_source_files_and_format() {
    for bytes in [
        b"\xEF\xBB\xBFoutput r = 42\r\n".to_vec(),
        encode_utf16("output r = 42\r\n", [0xFF, 0xFE], u16::to_le_bytes),
        encode_utf16("output r = 42\r\n", [0xFE, 0xFF], u16::to_be_bytes),
    ] {
        let mut source = NamedTempFile::new().unwrap();
        source.write_all(&bytes).unwrap();
        let (stdout, stderr, success) = run_blots_bin(&[source.path().to_str().unwrap()], None);
        assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
        assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":42.0}"#);

        let formatted = NamedTempFile::new().unwrap();
        let (_, stderr, success) = run_blots_bin(
            &[
                "--format",
                source.path().to_str().unwrap(),
                formatted.path().to_str().unwrap(),
            ],
            None,
        );
        assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
        assert_eq!(
            fs::read_to_string(formatted.path()).unwrap().trim(),
            "output r = 42"
        );
    }
}

#[test]
fn test_utf8_bom_and_utf16_stdin_evaluate_and_json() {
    for bytes in [
        b"\xEF\xBB\xBFoutput r = inputs.s\r\n".to_vec(),
        encode_utf16("output r = inputs.s\r\n", [0xFF, 0xFE], u16::to_le_bytes),
        encode_utf16("output r = inputs.s\r\n", [0xFE, 0xFF], u16::to_be_bytes),
    ] {
        let (stdout, stderr, success) =
            run_blots_bin(&["-e", "-i", r#"{"s": "café"}"#], Some(&bytes));
        assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
        assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":"café"}"#);
    }

    let utf16_json = encode_utf16(r#"{"x": 11}"#, [0xFF, 0xFE], u16::to_le_bytes);
    let (stdout, stderr, success) = run_blots_bin(&["output r = inputs.x"], Some(&utf16_json));
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":11.0}"#);
}

#[test]
fn test_invalid_encoding_on_stdin_reports_error() {
    for bad in [
        b"\x80\x81".as_slice(),
        b"\xFF\xFE\x61".as_slice(),
        b"\xFF\xFE\x00\xD8".as_slice(),
    ] {
        let (_, stderr, success) = run_blots_bin(&["output r = 1"], Some(bad));
        assert!(!success);
        assert!(
            String::from_utf8_lossy(&stderr).contains("[input error] Failed to read stdin:"),
            "stderr: {}",
            String::from_utf8_lossy(&stderr)
        );

        let (_, stderr, success) = run_blots_bin(&["-e"], Some(bad));
        assert!(!success);
        assert!(
            String::from_utf8_lossy(&stderr).contains("[input error] Failed to read stdin:"),
            "stderr: {}",
            String::from_utf8_lossy(&stderr)
        );
    }
}

#[test]
fn test_deeply_nested_expression_does_not_overflow_stack() {
    let source = format!("output r = {}1{}", "(".repeat(155), ")".repeat(155));
    let (stdout, stderr, success) = run_blots_bin(&["-e"], Some(source.as_bytes()));
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    assert_eq!(String::from_utf8_lossy(&stdout).trim(), r#"{"r":1.0}"#);
}

#[test]
fn test_redirected_evaluation_error_has_no_ansi_escapes() {
    let (stdout, stderr, success) = run_blots_bin(&["output r = missing_name"], None);
    assert!(!success);
    assert!(
        !stdout.contains(&0x1B),
        "stdout contained ESC: {:?}",
        String::from_utf8_lossy(&stdout)
    );
    assert!(
        !stderr.contains(&0x1B),
        "stderr contained ESC: {:?}",
        String::from_utf8_lossy(&stderr)
    );
}

#[test]
fn test_powershell_completions() {
    let (stdout, stderr, success) = run_blots_bin(&["--completions", "powershell"], None);
    assert!(success, "stderr: {}", String::from_utf8_lossy(&stderr));
    let script = String::from_utf8_lossy(&stdout);
    assert!(script.contains("Register-ArgumentCompleter -Native -CommandName 'blots'"));
}

#[cfg(windows)]
#[test]
fn test_windows_unquoted_json_input_prints_powershell_hint() {
    let (_, stderr, success) = run_blots_bin(&["-i", "{x: 42}", "output r = inputs.x"], None);
    assert!(!success);
    let stderr = String::from_utf8_lossy(&stderr);
    assert!(stderr.contains("[input error]"), "stderr: {}", stderr);
    assert!(
        stderr.contains("Windows PowerShell 5.1 strips double quotes")
            && stderr.contains(r#"'{\"x\": 42}'"#),
        "stderr: {}",
        stderr
    );
}
