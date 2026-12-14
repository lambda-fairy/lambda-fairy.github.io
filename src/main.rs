use std::{env, fs, path::Path, thread, time::Duration};

use anyhow::{Result, bail};
use lambda_fairy::{
    assets::build_assets, blog_manifest::build_blog_manifest, blog_post::build_blog_posts,
};
use notify_debouncer_mini::{DebouncedEventBatch, notify::RecursiveMode};

fn main() -> Result<()> {
    let output_base = Path::new("_site");

    let mut args = env::args();
    args.next();
    match args.next().as_deref() {
        None => build(output_base),
        Some("clean") => {
            fs::remove_dir_all(output_base)?;
            Ok(())
        }
        Some("watch") => watch(output_base),
        Some(arg) => bail!("unknown option: {arg}"),
    }
}

fn watch(output_base: &Path) -> Result<()> {
    let output_base_clone = output_base.to_owned();
    let mut debouncer = notify_debouncer_mini::new_debouncer(
        Duration::from_millis(200),
        move |result| match result {
            Ok(DebouncedEventBatch::Events(_) | DebouncedEventBatch::Rescan) => {
                if let Err(error) = build(&output_base_clone) {
                    println!("error: {error}");
                }
            }
            Ok(_) => {}
            Err(e) => println!("debouncer error: {:?}", e),
        },
    )?;

    debouncer
        .watcher()
        .watch(Path::new("."), RecursiveMode::Recursive)?;

    println!("watching...");
    loop {
        thread::sleep(Duration::from_hours(1));
    }
}

fn build(output_base: &Path) -> Result<()> {
    build_blog_manifest(output_base)?;
    build_blog_posts(output_base)?;
    build_assets(output_base)?;
    Ok(())
}
