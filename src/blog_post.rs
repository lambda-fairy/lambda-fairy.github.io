use std::{mem, path::Path};

use anyhow::Result;
use comrak::{
    self, Arena,
    nodes::{AstNode, NodeCodeBlock, NodeHtmlBlock, NodeValue},
};
use maud::{Html, Output, ToHtml, html};
use syntect::{highlighting::ThemeSet, html::highlighted_html_for_string, parsing::SyntaxSet};

use crate::{
    fresh::is_fresh,
    output::write_if_changed,
    page::Page,
    path_info::{PathInfo, PublishDate},
    views::{self, Comrak, ComrakRemovePTags},
};

pub fn build_blog_posts(output_base: &Path) -> Result<()> {
    for input_path in glob::glob("blog/*.md")? {
        let input_path = input_path?;
        let path_info = PathInfo::load(&input_path)?;
        let output_path = {
            let mut path = output_base.to_owned();
            path.push("blog");
            path.push(&path_info.slug);
            path.push("index.html");
            path
        };
        if is_fresh(&[&input_path], &output_path) {
            continue;
        }
        println!("[build] {}", path_info.slug);
        build_blog_post(&input_path, &path_info, &output_path)?;
    }
    Ok(())
}

fn build_blog_post(input_path: &Path, path_info: &PathInfo, output_path: &Path) -> Result<()> {
    let arena = Arena::new();
    let page = Page::load(&arena, input_path)?;

    highlight_code(page.content)?;
    expand_images(page.content);

    write_if_changed(output_path, blog_post(path_info.date, page).into_string())?;

    Ok(())
}

fn highlight_code<'a>(root: &'a AstNode<'a>) -> Result<()> {
    let ss = SyntaxSet::load_defaults_newlines();
    let ts = ThemeSet::load_defaults();
    let theme = &ts.themes["InspiredGitHub"];
    for node in root.descendants() {
        let mut data = node.data.borrow_mut();
        if let NodeValue::CodeBlock(code_block) = &mut data.value {
            let NodeCodeBlock { info, literal, .. } = &mut **code_block;
            let syntax = info
                .split(',')
                .map(str::trim)
                .filter_map(|token| ss.find_syntax_by_token(token))
                .next()
                .unwrap_or_else(|| ss.find_syntax_plain_text());

            let mut literal = mem::take(literal);
            if !literal.ends_with('\n') {
                // Syntect expects a trailing newline
                literal.push('\n');
            }

            let mut html = highlighted_html_for_string(&literal, &ss, syntax, theme)?;

            // Syntect adds an inline background which conflicts with our CSS
            assert!(html.starts_with("<pre "));
            html.replace_range(..html.find('>').unwrap() + 1, "<pre>");

            data.value = NodeValue::HtmlBlock(NodeHtmlBlock::new(html));
        }
    }
    Ok(())
}

fn expand_images<'a>(root: &'a AstNode<'a>) {
    for node in root.children() {
        let html = if let NodeValue::Paragraph = node.data.borrow().value
            && let Some(child_node) = only_child(node)
            && let Some(image_box) = ImageBox::extract_from(child_node)
        {
            Some(image_box.to_html())
        } else {
            None
        };

        if let Some(html) = html {
            node.data.borrow_mut().value = NodeValue::HtmlBlock(NodeHtmlBlock::new(html));
            node.children().for_each(|child| child.detach());
        }
    }
}

fn only_child<'a>(parent: &'a AstNode<'a>) -> Option<&'a AstNode<'a>> {
    parent
        .first_child()
        .filter(|first_child| first_child.same_node(parent.last_child().unwrap()))
}

struct ImageBox {
    href: Option<String>,
    src: String,
    alt: String,
    title: String,
}

impl ToHtml for ImageBox {
    fn append_html_to(&self, output: &mut Output) {
        output.push(html! {
            a.image-box href=(self.href.as_deref().unwrap_or(&self.src)) {
                img src=(self.src) alt=(self.alt) title=(self.title);
            }
        });
    }
}

impl ImageBox {
    fn extract_from<'a>(node: &'a AstNode<'a>) -> Option<Self> {
        let mut data = node.data.borrow_mut();
        if let NodeValue::Link(link) = &mut data.value {
            if let Some(child_node) = only_child(node)
                && let Some(inner_image_box @ Self { href: None, .. }) =
                    Self::extract_from_image(child_node)
            {
                let href = mem::take(&mut link.url);
                Some(Self {
                    href: Some(href),
                    ..inner_image_box
                })
            } else {
                None
            }
        } else {
            drop(data);
            Self::extract_from_image(node)
        }
    }

    fn extract_from_image<'a>(node: &'a AstNode<'a>) -> Option<Self> {
        let mut data = node.data.borrow_mut();
        if let NodeValue::Image(link) = &mut data.value {
            let src = mem::take(&mut link.url);
            let title = mem::take(&mut link.title);

            node.detach();
            data.value = NodeValue::Paragraph;
            drop(data);
            let alt = views::comrak_to_text(node);

            Some(Self {
                href: None,
                src,
                title,
                alt,
            })
        } else {
            None
        }
    }
}

fn blog_post(publish_date: PublishDate, page: Page<'_>) -> Html {
    let head_title = views::comrak_to_text(page.title);
    let draft_prefix = match publish_date {
        PublishDate::Draft => "[DRAFT] ",
        PublishDate::Published { .. } => "",
    };

    views::base(
        Some(format!("{draft_prefix}{head_title}")),
        html! {
            h1 {
                (ComrakRemovePTags(page.title))
            }
            p {
                @match publish_date {
                    PublishDate::Draft => small { "Draft – please do not share" },
                    PublishDate::Published { date } => (views::small_date(date)),
                }
            }
            (Comrak(page.content))
        },
    )
}
