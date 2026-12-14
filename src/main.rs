use std::{fs, path::Path, thread, time::Duration};

use anyhow::{Error, Result};
use lambda_fairy::{
    blog_manifest::render_blog_manifest,
    blog_post::render_blog_post,
    db::{Db, Diagnostic, MyDatabase},
    source::Sources,
};
use notify_debouncer_mini::{DebouncedEventBatch, notify::RecursiveMode};

fn main() -> Result<()> {
    let db = MyDatabase::new();

    let mut debouncer = notify_debouncer_mini::new_debouncer(
        Duration::from_millis(200),
        move |result| match result {
            Ok(DebouncedEventBatch::Events(_) | DebouncedEventBatch::Rescan) => {
                if let Err(error) = rebuild(&db) {
                    println!("error: {error}");
                }
            }
            Ok(_) => {}
            Err(e) => println!("debouncer error: {:?}", e),
        },
    )?;

    debouncer
        .watcher()
        .watch(Path::new("blog"), RecursiveMode::NonRecursive)?;

    println!("meow");
    loop {
        thread::sleep(Duration::from_hours(1));
    }
}

fn rebuild(db: &dyn Db) -> Result<()> {
    let sources = Sources::load(db, "blog")?;
    let mut ok = true;

    let manifest = render_blog_manifest(db, sources);
    report(
        "manifest",
        render_blog_manifest::accumulated(db, sources),
        &mut ok,
    );
    if let Some(manifest) = manifest {
        write_if_changed("_site/index.html", manifest)?;
    }

    for &source in sources.sources(db).values() {
        let post = render_blog_post(db, source);
        let slug = source.slug(db);
        report(slug, render_blog_post::accumulated(db, source), &mut ok);
        if let Some(post) = post {
            write_if_changed(format!("_site/blog/{slug}/index.html"), post)?;
        }
    }

    if ok {
        Ok(())
    } else {
        Err(Error::msg("compilation failed"))
    }
}

fn report(label: &str, diagnostics: Vec<&Diagnostic>, ok: &mut bool) {
    *ok &= diagnostics.is_empty();
    for Diagnostic { error } in diagnostics {
        println!("[{label}]: {error}");
    }
}

fn write_if_changed(path: impl AsRef<Path>, content: &str) -> Result<()> {
    let path = path.as_ref();
    if fs::read_to_string(path).is_ok_and(|old_content| old_content == content) {
        return Ok(());
    }
    println!("write {}", path.display());
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    fs::write(path, content)?;
    Ok(())
}
