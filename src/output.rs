use std::{
    fs::{self, OpenOptions},
    path::Path,
    time::SystemTime,
};

use anyhow::Result;

pub fn copy_with_parents(
    input_path: impl AsRef<Path>,
    output_path: impl AsRef<Path>,
) -> Result<()> {
    if let Some(parent) = output_path.as_ref().parent() {
        fs::create_dir_all(parent)?;
    }
    fs::copy(input_path, output_path)?;
    Ok(())
}

pub fn write_if_changed(path: impl AsRef<Path>, content: impl AsRef<[u8]>) -> Result<()> {
    let path = path.as_ref();
    if fs::read(path).is_ok_and(|old_content| old_content == content.as_ref()) {
        OpenOptions::new()
            .write(true)
            .open(path)?
            .set_modified(SystemTime::now())?;
        return Ok(());
    }
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    fs::write(path, content)?;
    Ok(())
}
