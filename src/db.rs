use anyhow::Error;
use salsa::{Database, Storage};

#[salsa::db]
pub trait Db: Database {}

#[salsa::db]
#[derive(Clone)]
pub struct MyDatabase {
    storage: Storage<Self>,
}

impl MyDatabase {
    pub fn new() -> Self {
        Self {
            storage: Storage::new(None),
        }
    }
}

#[salsa::db]
impl Database for MyDatabase {}

#[salsa::db]
impl Db for MyDatabase {}

#[salsa::accumulator]
#[derive(Debug)]
pub struct Diagnostic {
    pub error: Error,
}
