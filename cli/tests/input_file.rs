use std::process::{Command, Output};

fn assert_input_error(output: Output, path: &str) {
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{}", stderr);
    assert!(stderr.contains(path), "{}", stderr);
    assert!(!stderr.contains("panicked"), "{}", stderr);
}

#[test]
fn missing_file_and_directory_report_input_errors() {
    for path in &["tests/missing.kalker", "tests"] {
        let output = Command::new(env!("CARGO_BIN_EXE_kalker"))
            .arg("--input-file")
            .arg(path)
            .output()
            .unwrap();
        assert_input_error(output, path);
    }
}

#[cfg(unix)]
#[test]
fn reads_input_pipe_once_and_reports_invalid_utf8() {
    use std::io::Write;
    use std::process::Stdio;

    let run = |input: &[u8]| {
        let mut child = Command::new(env!("CARGO_BIN_EXE_kalker"))
            .args(&["--input-file", "/dev/stdin", "2*x"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child.stdin.take().unwrap().write_all(input).unwrap();
        child.wait_with_output().unwrap()
    };

    assert_input_error(run(b"\xff"), "/dev/stdin");
    let output = run(b"x=21;");
    assert!(output.status.success());
    assert_eq!(String::from_utf8_lossy(&output.stdout).trim(), "= 42");
}
