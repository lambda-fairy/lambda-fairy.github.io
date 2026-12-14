use anyhow::{Context, Result};
use comrak::{
    Arena, Options,
    nodes::{AstNode, NodeHeading, NodeValue},
};
use once_cell::sync::Lazy;
use salsa::Database;

use crate::source::Source;

#[derive(Clone, Copy)]
pub struct Page<'a> {
    pub title: &'a AstNode<'a>,
    pub content: &'a AstNode<'a>,
}

impl<'a> Page<'a> {
    pub fn parse(db: &dyn Database, arena: &'a Arena<'a>, source: &Source) -> Result<Self> {
        let content = comrak::parse_document(arena, source.content(db), &COMRAK_OPTIONS);

        let title = content
            .first_child()
            .filter(|node| {
                let mut data = node.data.borrow_mut();
                if let NodeValue::Heading(NodeHeading { level: 1, .. }) = data.value {
                    // Split the title into a separate document
                    data.value = NodeValue::Paragraph;
                    let title_document = arena.alloc(NodeValue::Document.into());
                    title_document.append(node);
                    true
                } else {
                    false
                }
            })
            .with_context(|| format!("{}: missing title", source.slug(db)))?;

        Ok(Self { title, content })
    }
}

pub static COMRAK_OPTIONS: Lazy<Options> = Lazy::new(|| {
    let mut options = Options::default();
    options.extension.table = true;
    options.extension.header_id_prefix = Some("".to_string());
    options.extension.footnotes = true;
    options.parse.smart = true;
    options.render.r#unsafe = true;
    options
});
