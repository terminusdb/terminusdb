//! Generates the embedded application asset table.
//!
//! When TERMINUSDB_EMBEDDED_APPS_DIR points at an assembled applications
//! tree (set only by the single-file release build), every file in it is
//! compiled into the library and served from memory. Otherwise the table is
//! empty and static files are served from disk as before.

use std::env;
use std::fs;
use std::path::Path;

fn main() {
    println!("cargo:rerun-if-env-changed=TERMINUSDB_EMBEDDED_APPS_DIR");
    let out_dir = env::var("OUT_DIR").unwrap();
    let dest = Path::new(&out_dir).join("embedded_apps.rs");

    let mut entries = Vec::new();
    if let Ok(dir) = env::var("TERMINUSDB_EMBEDDED_APPS_DIR") {
        println!("cargo:rerun-if-changed={dir}");
        let root = Path::new(&dir);
        if root.is_dir() {
            collect(root, root, &mut entries);
        }
    }
    entries.sort();

    let mut code = String::from("pub static EMBEDDED_APPS: &[(&str, &[u8])] = &[\n");
    for (rel, abs) in &entries {
        code.push_str(&format!("    ({rel:?}, include_bytes!({abs:?})),\n"));
    }
    code.push_str("];\n");
    fs::write(&dest, code).unwrap();
}

fn collect(root: &Path, dir: &Path, out: &mut Vec<(String, String)>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            collect(root, &path, out);
        } else if path.is_file() {
            let rel = path
                .strip_prefix(root)
                .unwrap()
                .to_str()
                .unwrap()
                .replace('\\', "/");
            out.push((rel, path.to_str().unwrap().to_string()));
        }
    }
}
