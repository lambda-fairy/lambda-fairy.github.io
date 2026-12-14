use std::path::Path;

use anyhow::{Context, Ok, Result};
use itertools::Itertools;
use time::{Date, Month};

pub struct PathInfo {
    pub date: PublishDate,
    pub slug: String,
}

impl PathInfo {
    pub fn load(path: impl AsRef<Path>) -> Result<Self> {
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

        Ok(PathInfo {
            date: PublishDate::from_parts(year, month, day).context("publish date")?,
            slug: slug.to_owned(),
        })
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
