use std::{ffi::OsStr, path::Path};

use anyhow::Result;

use crate::{fresh::is_fresh, output::copy_with_parents};

pub fn build_assets(output_base: &Path) -> Result<()> {
    for input_path in glob::glob("images/**/*")? {
        let input_path = input_path?;
        let Some(extension) = input_path.extension().and_then(OsStr::to_str) else {
            continue;
        };
        if !["jpg", "png", "svg"].contains(&extension) {
            continue;
        }
        build_asset(&input_path, output_base)?;
    }

    build_asset(Path::new("styles.css"), output_base)?;

    Ok(())
}

fn build_asset(input_path: &Path, output_base: &Path) -> Result<()> {
    let output_path = output_base.join(input_path);
    if is_fresh(&[input_path], &output_path) {
        return Ok(());
    }
    println!("[copy] {}", input_path.display());
    copy_with_parents(input_path, output_path)?;
    Ok(())
}
