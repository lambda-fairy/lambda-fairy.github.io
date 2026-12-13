use anyhow::{Result, ensure};
use comrak::{Arena, nodes::AstNode};
use itertools::Itertools;
use lambda_fairy::{
    page::Page,
    views::{self, ComrakRemovePTags},
};
use maud::{Html, html};
use std::{
    env,
    io::{self, Write},
};
use time::{Date, macros::format_description};

fn main() -> Result<()> {
    let args = env::args().collect::<Vec<_>>();
    ensure!(
        !args.is_empty() && args[1..].iter().all(|arg| arg.split(':').count() >= 3),
        format!("Usage: {} SLUG:INPUT_FILE ...", args[0]),
    );
    let entries: Vec<(&str, &str, &str)> = args[1..]
        .iter()
        .map(|arg| arg.splitn(3, ':').collect_tuple().unwrap())
        .collect::<Vec<_>>();
    build(&entries)
}

fn build(entries: &[(&str, &str, &str)]) -> Result<()> {
    let arena = Arena::new();

    let mut entries: Vec<BlogEntry> = entries
        .iter()
        .map(|&(date, slug, input_path)| {
            let date = Date::parse(date, &format_description!("[year]-[month]-[day]"))?;
            let page = Page::load(&arena, input_path)?;
            Ok(BlogEntry {
                date,
                slug: slug.to_string(),
                title: page.title,
            })
        })
        .collect::<Result<_>>()?;

    entries.sort_by(|a, b| {
        Ord::cmp(&a.date, &b.date)
            .reverse()
            .then_with(|| Ord::cmp(&a.slug, &b.slug))
    });

    let markup = blog_manifest(&entries);

    io::stdout()
        .lock()
        .write_all(markup.into_string().as_bytes())?;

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
                You’re welcome to reach out if this aligns with you.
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
