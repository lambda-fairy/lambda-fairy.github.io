use std::{fs, path::Path};

use anyhow::Result;

pub fn is_fresh(input_paths: &[impl AsRef<Path>], output_path: impl AsRef<Path>) -> bool {
    is_fresh_inner(input_paths, output_path).unwrap_or(false)
}

fn is_fresh_inner(input_paths: &[impl AsRef<Path>], output_path: impl AsRef<Path>) -> Result<bool> {
    let output_modified = fs::metadata(output_path)?.modified()?;
    for input_path in input_paths {
        let input_modified = fs::metadata(input_path)?.modified()?;
        if input_modified > output_modified {
            return Ok(false);
        }
    }
    Ok(true)
}
