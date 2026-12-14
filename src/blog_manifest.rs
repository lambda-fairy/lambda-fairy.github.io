use anyhow::Result;
use comrak::{Arena, nodes::AstNode};
use maud::{Html, html};
use salsa::Accumulator;
use time::Date;

use crate::{
    db::{Db, Diagnostic},
    page::Page,
    source::{PublishDate, Sources},
    views::{self, ComrakRemovePTags},
};

#[salsa::tracked(returns(as_ref))]
pub fn render_blog_manifest(db: &dyn Db, sources: Sources) -> Option<String> {
    match render_blog_manifest_inner(db, sources) {
        Ok(value) => Some(value),
        Err(error) => {
            Diagnostic { error }.accumulate(db);
            None
        }
    }
}

fn render_blog_manifest_inner(db: &dyn Db, sources: Sources) -> Result<String> {
    let arena = Arena::new();

    let mut entries = Vec::new();
    for source in sources.sources(db).values() {
        let PublishDate::Published { date } = source.date(db) else {
            continue;
        };
        let slug = source.slug(db).to_owned();
        let title = Page::parse(db, &arena, source)?.title;
        entries.push(BlogEntry { date, slug, title });
    }

    entries.sort_by(|a, b| {
        Ord::cmp(&a.date, &b.date)
            .reverse()
            .then_with(|| Ord::cmp(&a.slug, &b.slug))
    });

    Ok(blog_manifest(&entries).into_string())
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
