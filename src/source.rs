use std::{
    collections::HashMap,
    fs,
    path::{Path, PathBuf},
};

use anyhow::{Context, Ok, Result};
use itertools::Itertools;
use time::{Date, Month};

use crate::db::Db;

#[salsa::input(debug)]
pub struct Sources {
    #[returns(ref)]
    pub sources: HashMap<PathBuf, Source>,
}

impl Sources {
    pub fn load(db: &dyn Db, path: impl AsRef<Path>) -> Result<Self> {
        let mut sources = HashMap::new();
        for entry in fs::read_dir(path)? {
            let entry = entry?;
            if !entry
                .path()
                .extension()
                .is_some_and(|suffix| suffix == "md")
            {
                continue;
            }
            sources.insert(entry.path(), Source::load(db, entry.path())?);
        }
        Ok(Sources::new(db, sources))
    }
}

#[salsa::input(debug)]
pub struct Source {
    #[returns(copy)]
    pub date: PublishDate,
    #[returns(deref)]
    pub slug: String,
    #[returns(deref)]
    pub content: String,
}

impl Source {
    pub fn load(db: &dyn Db, path: impl AsRef<Path>) -> Result<Self> {
        let file_stem = path
            .as_ref()
            .file_stem()
            .context("file stem")?
            .to_str()
            .context("path is utf-8")?;

        let (year, month, day, slug) = file_stem
            .splitn(4, '-')
            .collect_tuple()
            .context("filename should have 4 parts")?;

        Ok(Source::new(
            db,
            PublishDate::from_parts(year, month, day).context("publish date")?,
            slug.to_owned(),
            fs::read_to_string(path)?,
        ))
    }
}

#[derive(Copy, Clone, Debug)]
pub enum PublishDate {
    Draft,
    Published { date: Date },
}

impl PublishDate {
    fn from_parts(year: &str, month: &str, day: &str) -> Result<Self> {
        if (year, month, day) == ("0", "draft", "0") {
            Ok(PublishDate::Draft)
        } else {
            let date = Date::from_calendar_date(
                year.parse()?,
                Month::try_from(month.parse::<u8>()?)?,
                day.parse()?,
            )?;
            Ok(PublishDate::Published { date })
        }
    }
}
