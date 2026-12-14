use std::path::{Path, PathBuf};

use anyhow::Result;
use comrak::{Arena, nodes::AstNode};
use maud::{Html, html};
use time::Date;

use crate::{
    fresh::is_fresh,
    output::write_if_changed,
    page::Page,
    path_info::{PathInfo, PublishDate},
    views::{self, ComrakRemovePTags},
};

pub fn build_blog_manifest(output_base: &Path) -> Result<()> {
    let output_path = output_base.join("index.html");
    let input_paths: Vec<PathBuf> = glob::glob("blog/*.md")?.collect::<Result<_, _>>()?;
    if is_fresh(&input_paths, &output_path) {
        return Ok(());
    }
    println!("[build] manifest");

    let arena = Arena::new();

    let mut entries = Vec::new();
    for input_path in input_paths {
        let source = PathInfo::load(&input_path)?;
        let PublishDate::Published { date } = source.date else {
            continue;
        };
        let slug = source.slug.to_owned();
        let title = Page::load(&arena, &input_path)?.title;
        entries.push(BlogEntry { date, slug, title });
    }

    entries.sort_by(|a, b| {
        Ord::cmp(&a.date, &b.date)
            .reverse()
            .then_with(|| Ord::cmp(&a.slug, &b.slug))
    });

    write_if_changed(output_path, blog_manifest(&entries).into_string())?;

    Ok(())
}

fn blog_manifest(entries: &[BlogEntry<'_>]) -> Html {
    views::base(
        None,
        html! {
            h1 { "Hi, I’m Chris!" }
            p {
                r#"
                I’m a software engineer based in Gadigal Country (Sydney), Australia.
                I have a decade of experience working full-stack in legacy codebases with tight compliance requirements and sensitive user data.
                I’m passionate about accessibility, inclusivity, and the role that technology plays in society.
                "#
            }
            p {
                "I’m currently on break, but am open to roles with a small team and hands-on social impact."
            }
            p {
                "In my personal life, I’m exploring embodiment through "
                em { "shibari" }
                r#"—the art of connection through rope.
                I am grateful to everyone who has joined me on this journey.
                "#
            }
            p {
                em { "tfae" }
                " stands for "
                em { "the following are equivalent" }
                ": the act of linking disparate ideas together."
            }
            ul.social-links {
                li {
                    a href="https://www.linkedin.com/in/tfae/" { "LinkedIn" }
                }
                li {
                    a href="https://instagram.com/tfae.tfae" { "Instagram" }
                }
            }
            h2 { "Blog" }
            ul.blog-manifest {
                @for entry in entries {
                    li {
                        a href={ "/blog/" (entry.slug) "/" } {
                            (ComrakRemovePTags(entry.title))
                        }
                        " "
                        (views::small_date(entry.date))
                    }
                }
            }
        },
    )
}

struct BlogEntry<'a> {
    date: Date,
    slug: String,
    title: &'a AstNode<'a>,
}
