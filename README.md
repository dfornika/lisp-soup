# lisp-soup

An idle art-toy where particles of Lisp pull, push and bond into little
programs. Watch the soup drift; tap a cluster to read the code it's made of.

Live: https://dfornika.github.io/lisp-soup/

## What you're looking at

The soup is about 1,200 particles (600 on a phone), each carrying one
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

Bonds keep to angles, softly. Each particle's `:angle` metadata says how
it likes to sit where it joins its parent, in 30-degree steps (180 is
straight on), and a particle's children spread evenly around it in the
order they sit, so clusters grow into chains, zigzags, curls, rings and
branches instead of knots. Within a cluster the table only pulls weakly
(`:kin`), so the bonds and angles hold its shape; the **Shape** slider
sets how firmly. Copies can turn a particle's angle a step either way,
so shapes evolve.

Bonds nest, so every cluster reads as a program: a particle's bonded
children are the lists inside its list. Tap a cluster to read its code.

**Clusters run their code**, a dozen steps a tick, and each action happens
at the particle that holds it: `swim` pushes that particle toward the
cluster's head and sets it waving side to side, `turn` leans it, `eat`
turns the light where it sits (the warm patches drifting about) into
energy, `glow` makes it shine and `stir` swirls the water. Swimming costs
energy, which seeps along bonds, so a cluster swims on what its eaters
catch. The water drags harder across a bond than along it, so a waving
chain glides along its length like an eel. `bite` and `link` are below;
`bud` and `share` do nothing yet.

**Clusters copy themselves.** A cluster that runs `copy` builds a copy of
its own program, part by part, from particles nearby: it reaches for a
loose particle of the kind the next part needs, draws it in and bonds it
into place, paying energy for each part. If none is loose it may take
one off the end of another cluster. The particle count stays fixed, so
clusters compete for parts, and reactions and snapped bonds hand parts
back. Copies aren't perfect: now and then a wrong kind slips in, a part
(and what hangs off it) is left out, an extra part goes in, and numbers
and `:stiff` drift. Each seed cluster starts a lineage (so does a chance
cluster the first time it copies), and every copy carries its lineage on
a generation further.

**Copying looks like cell division.** While a copy grows, a soft tie
holds it beside its parent, and with Cells on the two are drawn as one
cell with a waist that narrows as the copy fills in (with Cells off, a
faint link joins them). When the copy is done the waist pinches shut
from the middle, there's a small flash in the lineage's colour, and the
two cells are pushed gently apart. Every birth is kept in a family tree,
under its parent's; extinct branches are forgotten after a while, and
long-dead ancestors with a single line below them are folded away.

**Biting.** A cluster that runs `bite` may take one piece of a neighbour
of another lineage, for a little energy: a small cluster or a small
branch (three particles or fewer) whole, or else just the tip of a
bigger one, so size is armour. Most pieces are digested: they fall apart
into loose particles, hot for a moment, and their energy feeds the
biter. Now and then an intact branch is grafted onto the biter whole,
code and all, taking its lineage, like picking up a plasmid. A bite
where a link holds a cell cuts the tether instead.

**Colonies.** A `link` particle holds whole cells on long soft tethers
(rest length 50, against 11 for a bond). Each cell keeps its own
membrane, the tethers are drawn as ropes that sag when their cells come
close and sway with the water, a soft glow covers each colony, and
energy seeps along tethers as along bonds. Tethers are tougher than
bonds: a reaction doesn't cut them, they let go by themselves a quarter
as often, and strain is counted per cell, so a colony of small cells
isn't strained like one big clump. The copying size limit counts per
cell too (24), up to 72 particles in all, so colonies can copy. A link of links
makes a colony of colonies, with a bigger, fainter glow round it. When
a copy is done, its daughter sometimes stays tethered to its parent by
a new link (a loose link near them, or a loose particle turned into
one), as often as the `:stay` metadata on the program's root says;
copies drift `:stay`, so how colonial a lineage is can evolve. The
`twins` seed starts as a colony of a feeder and a swimmer. Links also
come together by chance, since a few loose particles are links.

**The arms race.** Every particle carries four traits, and a cell has
the average of its particles': fang (how well its bites get through),
shell (armour against bites, which slows its swimming), venom (stings
whoever eats it) and tough (shrugs off venom it eats). A copy's parts
take its parent's traits, each drifted a little; a grafted branch takes
the biter's; digested particles lose theirs, and their lineage. Seed
clusters start with traits of their own, up to 0.8 each (half of them none). A bite lands with a chance of 50% plus twice the biter's fang
less the prey's shell (between 3% and 97%), so a shell is useless once
hunters' fangs catch up with it, and a fang is wasted on prey without
shells. A venomous meal costs the biter energy, and may cost it the limb
it bit with, unless it's tough. Every trait costs upkeep (a little
energy per particle per tick), so a trait nobody needs drifts away
again. Copies drift each trait by up to ±0.1, so they can climb and
fall. Copies come quicker than they used to (a copier waits less for
parts, reaches further for them, and they cost less), so lineages run to
30 or 40 generations in 9,000 ticks. Even so, in the lab the traits
hold near where the seeds started rather than climbing or cycling:
hunters stay too few to press the prey hard. Shelled cells have paler, thicker rims; a hunter's bite glows red,
the sharper the brighter; venomous cells glow acid green. A bite turned
by a shell flashes white, a sting flashes green. **Race** opens a chart
of the race over time: hunters' average fang and tough against
everyone else's average shell and venom, over cells of a lineage, and
below it, dashed, how many hunters, shelled cells and venomous cells
there are (a trait of 0.15 or more counts). **Colour: traits** (beside
it) paints cells by what they are instead of whose they are: hunters
red, shelled cells blue, venomous cells green, plain ones grey, blends
between; **Colour: family** goes back to one colour per lineage.

**Tree** opens the family tree: time runs left to right, each line is
one cell from its birth to now (or to when it was last seen), copies
branch off their parent's line, living cells end in a dot, and extinct
branches fade. Lines are coloured by lineage, as the cells are. Tap a
line to light up that cell and everything descended from it: their
lines turn white and their clusters get a ring in the soup. Founders
that never copied are left out. **Newick** downloads the tree (and
**Copy** copies it): branch lengths are in ticks (60 a second at 1x),
and every node is labelled `b<birth>_L<lineage>_g<generation>`, with
`_extinct` on those with no living cluster; the founders hang from one
root, `soup`.

Tap a cluster to see its lineage, its generation
and, for a recent copy, its parent's code; the stats line counts copies,
living lineages and the furthest generation.

**Reactions** keep the soup from settling into a few big clumps. Each soup
gets a random table of reactions: when a particle of one kind touches one
of another (sometimes only with a third kind close by), they can change
kind, let go of their bonds, and release a burst that shoves everything
near apart, ripples the water and heats the neighbourhood. Hot particles
jostle, pull less, can't bond, and react more readily, so one burst can
set off others. Most reactions are small, a few are a good deal bigger
(their energies follow a power law), and now and then one is a real
cracker that flashes, sprays sparks wide, snaps every bond near it and
bangs. The bigger a cluster grows the more strained it is: its
bonds let go more often and its particles react more easily, so big
clumps tend to blow apart. Each reaction throws out a few bright sparks,
and **Sound** adds a soft crackle (off until you turn it on).

**New forces** and **New reactions** on the toolbar swap in a fresh
random force table or reaction table while the soup runs, which can
shake a settled soup up nicely.

**Tune** opens sliders for the table's strength, how far particles
reach, how much a bond holds, the current, how readily things react and
how unstable big clumps are, plus **New forces** and **New reactions** for
fresh random ones, EDN editors for both, and a volume slider while the
sound is on. All the rules are in
[`chem.cljc`](src/dfornika/lisp_soup/chem.cljc).

**Stir** changes what a touch does: drag to push the water along your
finger (or the mouse), and tap to send out a ring that shoves the
particles it passes. **Stir strength** in Tune sets how hard. Pinch and the wheel still zoom. Tap **Stir** again
to go back to picking and panning.

**Cells** (on to start with) draws every cluster of three or more as a
soft cell with an opal-like rim: its particles are drawn as big blobs in
a layer of their own, and a WebGL filter turns where they add up into
the cell and its edge, with the rim's colour turning with the way it
faces and slowly with time, in faint 30-degree facets, and a few glints
running along it. A reaction swells nearby cells for a moment. If the
filter can't be built on a device, the button doesn't show.

**Glow** (on to start with) gives every particle a big faint halo in its
kind's colour; halos add up where particles crowd, so a clump shines.
**Bonds** cycles how bonds are drawn: hidden (the default), lines, or faint (they still
hold; a tapped cluster shows its own bonds either way).
**Looking around.** Drag to pan (the soup wraps, so you can keep going),
and pinch or use the mouse wheel to zoom in, up to 10×. **Fit** zooms back
out to the whole soup. The view follows the cluster you tap; dragging
stops that, and **Follow** turns it back on.

Each soup comes from a seed (in the URL, `?seed=42`), and the simulation
is deterministic, so the same seed replays the same soup.

An earlier version had whole creatures made of code that swam, copied
themselves, bit and budded; it's in the git history before the chemistry
took over.

## Code layout

The simulation is portable `.cljc` (pure functions, seeded randomness that
gives the same numbers on the JVM and in JS). Only drawing and the page
are `.cljs`.

| file | what it does |
| --- | --- |
| `chem.cljc` | particles, kinds, the table, bonds, one tick of the soup, and its rules as EDN |
| `lang.cljc` | instruction set, interpreter with a step budget, tree helpers, the code printer |
| `tree.cljc` | the family tree: layout for drawing, and Newick |
| `mutate.cljc` | sloppy copying (for the copying layer to come) |
| `fluid.cljc` | the wrap-around water grid |
| `seeds.cljc` | the hand-written programs the soup starts from, as EDN |
| `rng.cljc` | counter-based random numbers, same on JVM and JS |
| `render.cljs` | PixiJS drawing, sparks included |
| `membrane.cljs` | the cells' outlines, a WebGL filter |
| `sound.cljs` | the crackle, with Web Audio |
| `ui.cljs`, `state.cljs`, `app.cljs` | the page, controls, the Tune panel and the code panel |

## Running it

```sh
npm install
npm run dev          # http://localhost:8080 with hot reload
npm test             # the tests under node
clojure -X:test      # the same .cljc tests on the JVM
clojure -M:lab 3000  # fast-forward a soup on the JVM and print how it went
```

Pushes run the tests (node and JVM) and a release build in GitHub
Actions; pushes to `main` deploy to GitHub Pages (Settings > Pages >
Source: GitHub Actions).

## Credits

The pull and push between kinds is particle life (as in async-life). The
idea of programs that live, copy and evolve in a soup comes from Thomas
Ray's Tierra. The water follows the shape of Jos Stam's "stable fluids",
much simplified.
