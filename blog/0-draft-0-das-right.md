# Negative handling 🤔

Many unofficial stacker games, like Jstris and TETR.IO, are designed to be *delayless*:

- The next piece spawns as soon as the current one is placed;
- Filled lines clear instantly;
- Attacks appear almost immediately on the opponent's board---limited only by network latency.

Delaylessness is attractive to expert players, as it removes all barriers to the expression of their skill.

## What is handling?

This concept extends to *handling*, or the sensitivity of the controls.
There are many such handling settings, but we'll talk about these:

- **Delayed Auto Shift (DAS)**: How long the *left* or *right* key must be held before it repeats;
- **Auto Repeat Rate (ARR)**: How often the *left* or *right* input repeats after DAS expires;
- **Soft Drop Factor (SDF)**: How much faster the piece will fall if the *down* key is held.

TODO IMAGE

Expert players often set ARR to zero and SDF to infinity.
This means that when they hold down the relevant key, the piece will teleport to that side of the board.
Such a "0ARR ∞SDF" configuration can allow for very fast play.
(DAS is left at a small but non-zero value, so that the middle columns can still be reached by quick tapping.)

TODO IMAGE

## But---

This raises the question:
What if ARR, DAS, and SDF are set to negative values?

No actual game allows this.
Because it's nonsense.
But, as a wise cat once said, [we're all mad here][cheshire], so let's think about what that means regardless :)

[cheshire]: https://www.youtube.com/watch?v=G4fHre-yRPY

## Negative SDF

The easiest case is with SDF.
If the SDF is made negative, then the piece can fall up instead of down.

This may seem useless---after all, the piece won't lock in place until it touches the ground.
But it does allow for funny placements like these:

TODO IMAGE

**Verdict:** Almost useless.
