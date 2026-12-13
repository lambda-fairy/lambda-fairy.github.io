# Returning to Maud

> [Maud] is a macro for writing HTML inside Rust.
> This approach enables type safety, simple deployment, and low runtime overhead.

[Maud]: https://maud.lambda.xyz

Maud is a very old library.
It's one of the first Rust procedural macros ever written---back when Rust didn't even have a stable API for them.

Recently, now that I have some free time, I've taken the opportunity to revisit past decisions and clean things up.
Here are a few changes I've landed, and one that I'd like to work on next.

## Rename API types

The core Maud types were called `Markup`, `PreEscaped`, and `Render`.
These names were inspired by a Haskell library called [`blaze-markup`][blaze-markup], which generates both HTML and XML with the same syntax.

[blaze-markup]: https://hackage.haskell.org/package/blaze-markup

However, since then, I've oriented Maud toward generating HTML only.
And I've gotten feedback that the names were confusing.
So now the types are called [`Html`][Html] and [`ToHtml`][ToHtml], and it's clear what they mean.

[Html]: https://docs.rs/maud/*/maud/struct.Html.html
[ToHtml]: https://docs.rs/maud/*/maud/trait.ToHtml.html

## Use `Cow<str>` instead of `T: AsRef<str>`

The `Html` type (which used to be called `PreEscaped`) originally wrapped any type that implemented `AsRef<str>`.
However, as time went on, it became apparent that it's only used for `String` (for dynamic content) and `&'static str` (for constants).

That's why the library now uses [`Cow<'static, str>`][cow] which selects between these two choices at runtime.
The performance impact is negligible and it's one fewer generic parameter to think about.

[cow]: https://doc.rust-lang.org/std/borrow/enum.Cow.html

## Lazy rendering

Maud's entry point is the [`html!`][html!] macro, which allocates a new buffer on the heap every time it's called.

[html!]: https://docs.rs/maud/*/maud/macro.html.html

To be clear, heap allocations are okay!
The problem is *perception*.

If you're aware of it, the knowledge that every `html!` call allocates can feel grating.
Most people who raise this issue aren't driven by metrics; they're driven by the niggling feeling that they're leaving performance gains on the table, no matter how small.[^metrics]

[^metrics]: For concrete metrics, see benchmarks for [Maud vs Hypertext][table].

[table]: https://web.archive.org/web/20260625233035/https://askama-rs.github.io/template-benchmark/results.svg

With that in mind, I introduced a separate entry point: the [`html_lazy!`][html_lazy!] macro.
Instead of allocating a new buffer, it constructs a closure that writes to an existing one.

[html_lazy!]: https://docs.rs/maud/*/maud/macro.html_lazy.html

The reason it's a separate macro, instead of changing `html!`, is ergonomics.
Using closures means that every invocation is a distinct concrete type.
It also adds ceremony about which parameters are moved or borrowed.
Code like this example (adapted from a [real project][kompari]) would be difficult to express with a closure-based design.

[kompari]: https://github.com/linebender/kompari/blob/2643680d3e54a34b354a2dac5c62765c49d86176/kompari_html/src/report.rs#L250-L254

```rust
// Renders a list of `Html` objects, returning early on error.
let rendered_diffs: Vec<Html> = diffs
    .par_iter()
    .enumerate()
    .map(|(id, pair_diff)| render_pair_diff(config, id, pair_diff))
    .collect::<kompari::Result<Vec<_>>>()?;
```

Ergonomics is also why this approach is feasible now.
Rust 2024 introduced [implicit lifetime captures in `impl Trait`][3498], which allows for code like this:

```rust
fn borrows_argument(name: &str) -> impl ToHtml {
    html_lazy! {
        "Hello, my name is" (name)
    }
}
```

Without implicit capture, the lifetimes would need to be written explicitly:[^pedantry]

```rust
fn borrows_argument<'a>(name: &'a str) -> impl ToHtml + 'a {
    // ...
}
```

[3498]: https://rust-lang.github.io/rfcs/3498-lifetime-capture-rules-2024.html

[^pedantry]: As mentioned in the RFC, this is technically incorrect, and should be `impl use<'a> ToHtml` instead.

## Future: context-aware escaping

[Context-aware escaping][cae] is the bane of my existence.
Every time it comes up, I spend hours thinking about different designs and get nothing else done.
I would love to land it once and for all and never think about it again.

[cae]: https://latte.nette.org/en/safety-first

Jokes aside, context awareness is the observation that different parts of HTML syntax treat content differently.
For example, inside a paragraph (`<p>`), it's invalid to have a literal `<` as that can close the paragraph prematurely.
Instead, it's *escaped* using the `&lt;` sequence:

```html
<p>6 is less than 7, that is, 6 &lt; 7.</p>
```

On the other hand, inside an attribute delimited by double quotes, the character to watch out for is the double quote itself:

```html
<img
    src="pony.png"
    title="The pony known as &quot;Pinkie Pie&quot;">
```

(In fact, the HTML parsing specification [doesn't care][parsing] about `<` characters inside quoted attribute values, though it might look suspicious to a human reading it.)

[parsing]: https://html.spec.whatwg.org/multipage/parsing.html#attribute-value-(double-quoted)-state

And `<script>` elements don't accept HTML entities at all---they must use JavaScript string escapes instead:

```html
<script>
    alert("6 is less than 7, that is, 6 \x3C 7.");
</script>
```

A context-aware template library has to model all these distinctions (and more), and expose them to the user in a way that makes sense.

Ultimately, context-aware escaping is a huge API design problem.
We have prior art in [`html/template`][html/template] and [Trusted Types][trusted_types], but still it's a lot of effort to translate these ideas into idiomatic Rust.
It's an amazing feature, though, and I'm keen to add it to Maud next.

[html/template]: https://pkg.go.dev/html/template
[trusted_types]: https://developer.mozilla.org/en-US/docs/Web/API/Trusted_Types_API

## The purpose of Maud

This brings up an interesting question.
Given all the high-quality HTML template libraries out there, what is the purpose of Maud?

I think that **Maud excels for small-scale development**.
It's for that debug dashboard, image analysis report, or personal blog.

It's also a **testbed for experimental ideas**.
I haven't mentioned them yet, but [CSP nonces][nonce] and [out-of-order patching][ooo] both seem very interesting, and I'd love to explore them in the future.

[nonce]: https://content-security-policy.com/nonce/
[ooo]: https://developer.mozilla.org/en-US/docs/Web/HTML/Reference/Elements/template#out-of-order_patching

Context-aware escaping aligns perfectly with both of these principles.
Someone who's adding a web frontend as a side project won't have an in-depth understanding of HTML parsing rules, and might fall into traps like mixing user inputs in JavaScript.
Having the library enforce security makes web development more accessible, in the same way that Rust expands the audience for systems programming.

It's an exciting time to return to Rust and Maud, and I'm looking forward to seeing where these ideas can go.

[![Pinkie Pie, a pink pony, hugging Maud Pie, her gray sister.](/images/2026/pinkie-hug.jpg)](https://www.deviantart.com/tikrs007/art/Pinkie-Huggg-798402843)
