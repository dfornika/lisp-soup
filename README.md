# lisp-soup

An idle art-toy where little Lisp programs live, copy themselves and
evolve. Watch the soup drift; tap a creature to read the code it's made of.

Live: https://dfornika.github.io/lisp-soup/

## Chemistry (the default view)

The soup opens in **Chemistry**: about 1,200 particles, each carrying one
small piece of code, like `(swim 2)`, `(eat)` or `(when)` (a list with its
own atoms and no lists inside). A particle's kind is the symbol at its
head (maths and senses count as one kind), and its colour shows the kind.

Kinds pull and push each other through a table, the way colours do in
particle life: everything pushes apart when very close, and further out
each pair pulls or pushes by the table, which needn't be symmetric, so
things chase. Particles that are drawn to each other bond when they
touch, if the one taking the other has room (`do` holds four, `if` and
`when` three, `rep` and maths two, actions one). Bonds are springs that
snap when pulled too far, and now and then let go by themselves. The
water carries everything, so currents stretch and tear clusters.

Bonds nest, so every cluster reads as a program: a particle's bonded
children are the lists inside its list. Tap a cluster to read its code.
Nothing runs the code yet; that's the next layer.

**Tune** opens sliders for the table's strength, how far particles
reach, how much a bond holds and the current, plus **New table** for a
fresh random table and an EDN editor for the table itself. All the
rules are in [`chem.cljc`](src/dfornika/lisp_soup/chem.cljc).

**Creatures** switches to the older simulation, below.

## What you're looking at

Every creature is a small program written in a tiny Lisp. Its **body is
its code**: each list `( ... )` in the program is one segment, an
elongated rounded bar, and a list's child lists hang off its end, joined
by little bolts. So the body has the same shape as the code tree. Dots
along a segment are the atoms in that list (instructions, senses,
numbers).

Every creature has a **head** at the front, where its root list
starts. A list with no lists inside it is the end of a limb, and grows a
little **tail**, unless it reads `light`: then it ends in another head,
a head on a stalk. Long segments bend in the middle as well as at their
bolts, so bodies flex in a wave from head to tail, bend away from the
current and trail behind a turn. Floppy segments sway the most.

**Metadata sets the look; code sets the behaviour.** Metadata on a list,

```clojure
^{:hue 0.3 :len 22 :curve -0.6 :stiff 0.2 :width 8} (eat)
```

sets that segment's colour, length, bend, stiffness and thickness, and
`:head` (0 to 1) decides a limb's end: 0.5 or more grows a head there,
less gives it a tail. Keys
left out are filled in from a hash of the code inside the list, so the
same code always looks the same, and a small change in the code can bend
or recolour a limb. Stiffness matters physically too: stiff bodies swim
more efficiently, floppy ones get carried by the water.

**The code decides what it does.** Each tick a creature runs its program
with a small step budget (each list costs a step; long programs only
partly run):

| kind | instructions |
| --- | --- |
| act | `(swim n)` `(turn n)` `(eat)` `(copy)` `(glow n)` `(stir n)` `(share)` `(bite)` `(bud)` |
| sense | `light` `energy` `near` `flow` `age` `rnd` |
| control | `do` `if` `when` `rep` |
| math | `+` `-` `*` `max` `min` `<` `>` |

`eat` turns light into energy (light comes from a few bright patches that
drift around). `copy` copies a bit more of the creature each time it
runs; when the copy is whole, a child is born with half its parent's
energy. Copies are sloppy: numbers get nudged, instructions swapped,
forms dropped, doubled or invented, and metadata drifts. Creatures die
when they run out of energy or grow old, and a reaper keeps the soup from
overfilling.

**Biting and budding.** `(bite)` bites the nearest creature if it's
close and from another line (kin don't bite kin): the biter takes some
of its energy, and now and then tears off a limb, which feeds it too
and leaves the bitten creature shorter. `(bud)` is a second way to
reproduce: the limb holding the `bud` pinches off at once as a new
creature (the root's instruction plus that limb, copied sloppily), and
the parent keeps all of itself. If the `bud` sits right on the root,
the creature splits whole.

**Plasmids.** `(share)` passes one of a creature's metadata maps to its
nearest neighbour, the way bacteria swap plasmids, so looks can spread
sideways between lineages without any code changing.

**The water.** The soup wraps around at the edges and sits in a coarse,
cheap fluid: a swirling background current, plus whatever the creatures
do to it (swimming pushes water back, `stir` spins it). The faint drifting
motes show the flow.

**Looking around.** Tap a creature to read its code. Drag to pan (the
world wraps, so you can keep going), and pinch or use the mouse wheel to
zoom in, up to 10×. **Fit** zooms back out to the whole soup.
The view follows the creature you tap, keeping it in the middle across
the wrap; dragging stops that, and **Follow** turns it back on.

Each soup comes from a seed (in the URL, `?seed=42`), and the whole
simulation is deterministic, so the same seed replays the same soup.

## Hand-written seeds

The soup starts from seven creatures in
[`seeds.cljc`](src/dfornika/lisp_soup/seeds.cljc): a light-eating
*drifter*, a wandering *swimmer*, a *seeker* that swims through the dark
and stops in the light, a *whirl* that spins the water, a *sharer*
that hands out plasmids, a *biter* that bites whoever comes close and
grazes the rest of the time, and a *budder* that grows from cuttings. When the soup runs nearly empty, a fresh seed
creature drifts in.

## Code layout

The simulation is portable `.cljc` (pure functions, seeded randomness that
gives the same numbers on the JVM and in JS). Only drawing and the page
are `.cljs`.

| file | what it does |
| --- | --- |
| `lang.cljc` | instruction set, interpreter with a step budget, tree helpers, the code printer |
| `mutate.cljc` | sloppy copying and plasmid transfer |
| `body.cljc` | program tree → segments, as plain data |
| `fluid.cljc` | the wrap-around water grid |
| `world.cljc` | creatures, light, one tick of the soup |
| `rules.cljc` | every tuning number, as one EDN map |
| `seeds.cljc` | the starting creatures, as EDN |
| `rng.cljc` | counter-based random numbers, same on JVM and JS |
| `render.cljs` | PixiJS drawing |
| `ui.cljs`, `state.cljs`, `app.cljs` | the page, controls and the code panel |

## Running it

```sh
npm install
npm run dev          # http://localhost:8080 with hot reload
npm test             # the tests under node
clojure -X:test      # the same .cljc tests on the JVM
clojure -M:lab 30000 # fast-forward a soup on the JVM and print how it went
```

Pushes run the tests (node and JVM) and a release build in GitHub
Actions; pushes to `main` deploy to GitHub Pages (Settings > Pages >
Source: GitHub Actions).

## Credits

The soup's loop of self-copying programs, sloppy copies and a reaper is
borrowed from Thomas Ray's Tierra. The water follows the shape of Jos
Stam's "stable fluids", much simplified.
