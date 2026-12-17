use std::{env, fs, path::Path, path::PathBuf};

fn main() {
    let crate_dir = PathBuf::from(
        env::var_os("CARGO_MANIFEST_DIR").expect("Cargo did not set CARGO_MANIFEST_DIR"),
    );
    let out_dir = PathBuf::from(env::var_os("OUT_DIR").expect("Cargo did not set OUT_DIR"));
    let llguidance_include = PathBuf::from(
        env::var_os("DEP_LLGUIDANCE_INCLUDE")
            .expect("llguidance_c_impl did not set DEP_LLGUIDANCE_INCLUDE"),
    );
    let cbindgen_config = crate_dir.join("cbindgen.toml");

    println!("cargo::rerun-if-changed=src");
    println!("cargo::rerun-if-changed=cbindgen.toml");
    println!("cargo::rerun-if-changed=cpp/llguidance.h");
    println!("cargo::rerun-if-changed=cpp/llguidance_bg.h");

    let upstream_header = llguidance_include.join("llguidance.h");
    println!("cargo::rerun-if-changed={}", upstream_header.display());
    check_up_to_date(
        &crate_dir.join("cpp/llguidance.h"),
        &upstream_header,
        &format!(
            "cd {} && cp {} cpp/llguidance.h",
            shell_quote(&crate_dir),
            shell_quote(&upstream_header)
        ),
    );

    let config = cbindgen::Config::from_file(&cbindgen_config)
        .unwrap_or_else(|error| panic!("Failed to read {}: {error}", cbindgen_config.display()));
    let generated_header = out_dir.join("llguidance_bg.h");
    cbindgen::Builder::new()
        .with_config(config)
        .with_crate(&crate_dir)
        .generate()
        .unwrap_or_else(|error| panic!("Failed to generate llguidance_bg.h: {error}"))
        .write_to_file(&generated_header);
    check_up_to_date(
        &crate_dir.join("cpp/llguidance_bg.h"),
        &generated_header,
        &format!(
            "cd {} && cbindgen --config cbindgen.toml --output cpp/llguidance_bg.h .",
            shell_quote(&crate_dir)
        ),
    );
}

fn check_up_to_date(checked_in: &Path, expected: &Path, update_command: &str) {
    let read = |path: &Path| {
        fs::read(path).unwrap_or_else(|error| panic!("Failed to read {}: {error}", path.display()))
    };
    assert!(
        read(checked_in) == read(expected),
        "{} is out of date; run `{update_command}`",
        checked_in.display()
    );
}

/// Quotes a path for POSIX shells so the printed update commands work from any
/// directory and with paths that contain spaces or other special characters.
fn shell_quote(path: &Path) -> String {
    format!("'{}'", path.display().to_string().replace('\'', r"'\''"))
}
