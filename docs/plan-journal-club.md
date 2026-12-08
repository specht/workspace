# Plan: Journal Club, a series of papers to read and build

Students read a classic paper of computer graphics in the original and
build what it presents, guided step by step at first, less from paper to
paper. The idea came from Beier and Neely's paper on morphing (SIGGRAPH
1992), which the maintainer found after a video on the morphs in »Black or
White«: something students can relate to, historical, and a glimpse of
scientific publishing. Discussed with the maintainer on 6 December 2026.

## State (6 December 2026)

Built on the branch `journal-club`:

- the Handbuch page »Ein Paper lesen« (`reference/papers`, in its own
  section before »Personen«), with three drawings of the passes
  (`bilder/durchgaenge.py`);
- the first activity, »Median Cut und Dithering« (`median-cut-dithering`,
  Heckbert 1982), and the section »Journal Club« with it in the catalog,
  after »Software entwerfen«. The section entered the catalog with one card
  because an activity outside the catalog is not served at all (404), so
  the maintainer could not look at it otherwise; whether it goes into
  `main` with one card or two is the maintainer's decision.

A demo page with all eight papers, each with a small live implementation
(Claude artifact, private to the maintainer), shows what students would
build; its code is a starting point for the teasers and widgets.

### »Median Cut und Dithering« (median-cut-dithering)

- **Four languages** (Ruby, Python, Dart, JavaScript; `languages:` in the
  meta block, the base tasks in JavaScript with `ruby:`, `python:`, `dart:`
  variants, added by a script and read through). Ruby and Python name their
  functions in snake_case (`longest_side`, `median_cut`). Their runners
  shrink the photo to 500 pixels wide: on the whole photo 256 colours with
  dithering took 82 s in Ruby and 116 s in Python, now about 20 and 28 s
  (16 colours: 2 to 3 s); Dart takes 4.5 s on the whole photo. 128 examples
  in `task-examples.yaml`, all as expected in the Workspace image.
- The starter (`src/static/median-cut-dithering`, fetched with `wget`): a
  viewer page that is not changed (`index.html`, `viewer.js`: the original
  beside the result, a choice of palette, the number of colours, dithering,
  the palette as a strip and the time), `quantize.js` with ten empty
  functions, and two photos from Wikimedia Commons, 1000 × 666
  (`bilder/photo.py` from the originals in `bilder/`, 2000 pixels wide):
  `street.png`, Kabukichō in Tokyo at night (Basile Morin, 2019, CC BY-SA
  4.0), where the Popularity Algorithm loses every sign, and `aurora.png`,
  an aurora over Norderney (Stephan Sprinz, 2024, CC BY 4.0), where median
  cut shows bands that dithering removes. The viewer offers both, with a
  credit line and link under the original. The maintainer chose them on
  6 December 2026 (»Street and sky are good, no animals«), after rejecting
  the morphing portraits (meant for morphing only), hot-air balloons
  (»small balloons and balloons are boring«) and a generated harbour
  (real photos first).
- The functions follow the paper's phases: `distance` (Heckbert's squared
  distance), `nearest`, `redraw` (phases 3 and 4 with eight fixed colours
  first, so that something shows at once), `coarse` and `popularity`
  (phases 1 and 2), `longestSide`, `split`, `average`, `medianCut`, then
  `dither`. Extras: `ditherClassic` (the four weights of the textbooks) and
  `improve` (one step of the fixed point algorithm in the paper, k-means).
  `stufen/quantize.js` is the finished file, `stufen/quantize-unclamped.js`
  the stage before »Die Schlieren«; `task-examples.yaml` runs every check
  against both and the starter (44 examples, all as expected in the
  Workspace image; the Ruby container's node 20 skips JavaScript checks).
- **Heckbert's dithering is not the textbook Floyd–Steinberg:** his
  pseudocode (p. 303) passes the error 3/8 right, 3/8 down, 1/4 diagonally;
  the four weights 7/16, 3/16, 5/16, 1/16 are not in the paper. Students
  build his; the extra compares.
- **Where the paper is silent**, decided for the checks and asked in the
  reflections: which box is split next (the one with the most colours;
  `medianCut` is checked only on data where every sensible rule agrees),
  ties (the first colour of the palette), odd numbers (the lower half one
  colour fewer), the border of the image (lost).
- **The streaks:** without a limit, the error grows where the palette
  cannot mix a colour (no blue for the tops) and runs through the picture,
  worst with 4 colours. Heckbert names the problem as open (p. 303). The
  task »Die Schlieren« asks for every value to stay between 0 and 255;
  `dither` accepts both versions, »Die Schlieren« only the clamped one (a
  row of pure red with black and white: unclamped, the third pixel turns
  white).
- What the photos show: eight fixed colours keep the signs and turn the
  rest black, the aurora into a few garish areas; the Popularity Algorithm
  gives the night all its colours and loses the signs; median cut keeps the
  signs at 16 colours, while the aurora breaks into bands that only get
  narrower up to 256; dithering removes them; unclamped, 4 colours draw
  long streaks in both.
- The teaser (`bilder/teaser.py`, numpy, following `stufen/quantize.js`
  rule for rule): the street in 16:9, the left half as it is, the right in
  16 colours, dithered. No palette strip: in a night photo half of it are
  dark tones that look alike (the maintainer noticed on the first teaser).
- The median cut drawing (`bilder/median-cut.py`): 600 colours of the
  street in red and green, in 1, 2 and 4 boxes (the dark pixels get small
  boxes, all bright signs share one); the points keep their colours,
  written as `rgb(…)`, which `render-svg.rb` leaves alone.
- Terms: Box, not »Schachtel« (the maintainer, 6 December 2026: »use
  english terms where appropriate«), Frame Buffer, Popularity Algorithm;
  in the checklist and `wording_test.rb`.

## Decided (the maintainer, 6 December 2026)

- **A section of its own, »Journal Club«, at the end of the catalog**
  (after »Software entwerfen«): it leans towards university more than
  school. (»So arbeitet man an der Universität« in the description was
  taken out again: too cheesy, the maintainer, 7 December 2026.)
- **Chronological order.** It fits the difficulty well, and it tells a
  story: each paper needs more computing power than the one before, and
  ideas build on each other (the minimal cut of image quilting before the
  seams of seam carving).
- **Start easy, but every paper exciting**, each with a teaser picture.
- **Titles are the technical term** (the maintainer, 7 December 2026):
  »Median Cut und Dithering«, »Perlin Noise«, »Boids«, »Morphing«, the
  words students meet again in other texts and programs; the card's text
  and the teaser carry the story.
- **No paper overlay on the card** (tried and dropped, 7 December 2026): the
  top of the first page laid on the teaser read as a white rectangle, not as
  a paper, and was too small on a phone. The teasers stay pictures only.
- **No activity »own choice« at the end.** A Journal Club session in class
  (a paper chosen, rebuilt, presented with a live demo, discussed) is an
  idea for the teacher note of the last paper.
- **Languages (6 December 2026, for every paper):** the usual languages,
  Ruby, Python, Dart and JavaScript, where the paper makes still pictures
  and that is appropriate; then, where it applies, the step into shaders
  with GLSL and WebGL, and so JavaScript. Ruby and Dart have no image
  library in the Workspace by default; a runner per
  language, given with the starter, reads the photo, calls the student's
  functions and writes `result.png`, which VS Code shows; in JavaScript a
  viewer page calls the functions itself. Packages are installed as in
  other activities: `gem install chunky_png`, Pillow (in the image),
  `dart pub get` with a `pubspec.yaml` (the maintainer: »We can install
  packages via rubygems, pip and pubspec.yaml«). The student's file has no
  package import, so that the `dart` check, which imports it from `/tmp`,
  still works.
- **Photos, not drawings, for morphing**: generated portraits (below).
- **The first activity builds median cut**, not only the nearest colour
  and the dithering: the whole of Heckbert’s algorithm, guided closely.

## The papers

All are free to read. ACM has been fully open access since 1 January 2026
(its backfile up to 2000 was opened earlier); `dl.acm.org` answers 403 to
`curl`, so the maintainer checks the links in a browser.

| # | Year | Paper | Free copy | New reading skill | Teaser |
| --- | --- | --- | --- | --- | --- |
| 1 | 1982 | Paul Heckbert, »Color Image Quantization for Frame Buffer Display«, Computer Graphics 16(3), SIGGRAPH ’82 | ACM, [10.1145/965145.801294](https://doi.org/10.1145/965145.801294) | Anatomy of a paper, the three passes | A night street in Tokyo, half of it in 16 colours, dithered |
| 2 | 1985 | Ken Perlin, »An Image Synthesizer«, Computer Graphics 19(3), SIGGRAPH ’85 | ACM, [10.1145/325165.325247](https://doi.org/10.1145/325165.325247) | Finding the part you need: the paper is about a whole language for pictures | A landscape from a noise heightmap, clouds and marble as insets |
| 3 | 1987 | Craig W. Reynolds, »Flocks, Herds, and Schools: A Distributed Behavioral Model«, Computer Graphics 21(4), SIGGRAPH ’87 | ACM, [10.1145/37402.37406](https://doi.org/10.1145/37402.37406); the author’s [HTML with figures](https://www.red3d.com/cwr/papers/1987/boids.html) | An algorithm from prose: the three rules are text, not pseudocode | A real starling murmuration (free licence) beside a frame of the simulation with trails |
| 4 | 1992 | Thaddeus Beier, Shawn Neely, »Feature-Based Image Metamorphosis«, Computer Graphics 26(2), SIGGRAPH ’92 | ACM, [10.1145/133994.134003](https://doi.org/10.1145/133994.134003) | From formula to code: notation, parameters, the paper’s pseudocode | A strip of the portraits morphing into each other |
| 5 | 1996 | John C. Hart, »Sphere Tracing: A Geometric Method for the Antialiased Ray Tracing of Implicit Surfaces«, The Visual Computer 12(10) | Springer is not free; the author’s manuscript of July 1994, uploaded by him to [ResearchGate](https://www.researchgate.net/publication/2792108) | Reading notation; a preprint is not the published version | A scene with soft shadows and shapes melting into each other |
| 6 | 2001 | Alexei A. Efros, William T. Freeman, »Image Quilting for Texture Synthesis and Transfer«, SIGGRAPH 2001 | ACM, [10.1145/383259.383296](https://doi.org/10.1145/383259.383296); the author’s [PDF](https://people.eecs.berkeley.edu/~efros/research/quilting/quilting.pdf) | Reproducing a figure (Figure 2 a, b, c), and going beyond the paper (seamless tiles) | Three bands (wall, pebbles, coffee), each a photo continued by quilting |
| 7 | 2003 | Patrick Pérez, Michel Gangnet, Andrew Blake, »Poisson Image Editing«, ACM Transactions on Graphics 22(3), SIGGRAPH 2003 | ACM, [10.1145/882262.882269](https://doi.org/10.1145/882262.882269) | Hard maths with tips: gradients, a system of equations, iteration | A balloon pasted with its blue sky beside the same balloon cloned into a sunset |
| 8 | 2007 | Shai Avidan, Ariel Shamir, »Seam Carving for Content-Aware Image Resizing«, ACM Transactions on Graphics 26(3), SIGGRAPH 2007 | ACM, [10.1145/1276377.1276390](https://doi.org/10.1145/1276377.1276390) | Reading on their own, little guidance | A wide photo and its narrowed version, the seams in red between them |

- **Heckbert instead of Floyd and Steinberg.** Floyd and Steinberg’s
  »An Adaptive Algorithm for Spatial Greyscale« (Proceedings of the SID
  17(2), 1976) was the first choice, but no free copy exists. Heckbert’s
  paper recommends their dithering and describes it (page 302, »The
  dithering technique we recommend is due to Floyd and Steinberg«), so
  students build it anyway, after median cut (a palette of K colours from
  a photo), the nearest colour of the palette, and the redrawn picture.
  Heckbert first described median cut in his bachelor’s thesis (1980), as
  the paper says itself: a paper that grew from a student’s work. His
  dithering is not quite theirs (see »Median Cut und Dithering« above).
- **Hart needs Perlin Noise** (`requires:`), not the GLSL activity: its
  shader part says what it needs, and the GLSL activity has ray marching
  of its own.
- **Later candidates:** Turner Whitted, »An Improved Illumination Model
  for Shaded Display« (1980), the original of recursive ray tracing, as a
  reading companion to `raytracing`.

## Perlin (1985), the second activity (built, 6 December 2026)

Slug `perlin-noise`, in the same four languages and, at the end, GLSL.
Read from the paper itself (the maintainer downloaded it):

- **Noise in the paper:** each point of the integer lattice gets, through a
  hash function `H`, »a pseudo-random value and x, y, and z gradient
  values«, a linear equation with gradient `[a,b,c]` and value `d`; off the
  lattice »a smooth (eg. cubic polynomial) interpolation between lattice
  equation coefficients, applied first in x …, then in y …, then in z«, and
  the interpolated equation is evaluated at the point. Interpolating the
  coefficients and then evaluating gives the same as evaluating at the
  corners and then interpolating, since evaluation is linear: a question
  for students. The paper does not say which hash, which polynomial, how
  long the gradients are, nor the range of the result.
- **Our version, 2D** (the paper's is 3D; for still pictures two dimensions
  suffice, and the page says so): `lattice(ix, iy)` is given in every
  language, a permutation of 0 to 255 and a table of 256 triples of whole
  numbers from −128 to 127 (Python `random.Random(1985)`), so that every
  language gets the same numbers and the checks the same results; gradient
  `a / 128`, `b / 128`, value `d / 256`. Students write `fade` (the cubic:
  0 and 1 at the ends, slope 0 there, so 3t² − 2t³, derived), `lerp`,
  `corner`, `noise`, `fractal` (the paper's 1/f sum over octaves),
  `turbulence` (the appendix: `abs(Noise(p / scale) * scale)`, scale halved
  down to the pixel size), `spline` (the paper's `marble_color`, »a spline
  function mapping scalars to color vectors«, here piecewise linear), then
  the paper's textures: boring marble, marble, clouds (»a color spline
  function with turbulence()«, Carl Ludwig's bubble backgrounds), corona.
- **Runner and viewer** as for Heckbert: `run.rb texture` writes
  `result.png`; JavaScript has a viewer page.
- **The shader step:** the paper animates the corona with
  `turbulence(v − frame * direction(v))`; students port `fade`, `corner`,
  `noise`, `turbulence` and the corona to GLSL in a `noise.frag`, shown
  full-window by a copy of the GLSL starter's `index.html` (the
  maintainer's own repository), with `iTime` as the paper's `frame`. The
  shader uses a hash formula instead of the table (GLSL ES 1.0 has no
  constant arrays), so its pattern differs: the paper's »H is best
  implemented as a hash function« in practice. Checked like the GLSL
  activity: `files` with `compile: glsl` and patterns.
- **History, checked:** the paper thanks MAGI (Mathematical Applications
  Group) for its facilities; MAGI made much of the computer imagery of
  »Tron« (1982), the light cycles among it. Whether Perlin developed noise
  for »Tron« or after it, the sources disagree, and Perlin's own page does
  not say: the page names only the facts. Academy Award for Technical
  Achievement in 1997 (Perlin's page, with the citation). »Improving
  Noise« (SIGGRAPH 2002): 6t⁵ − 15t⁴ + 10t³, since the second derivative
  of 3t² − 2t³ is not 0 at the ends (artefacts in bump mapping), and 12
  fixed gradients instead of 256 random ones, which bunch up (NVIDIA GPU
  Gems, chapter 5, by Perlin). Timings in the paper: the flame about 10
  minutes a frame on a Gould SEL 32/87, the marble vase about 20 minutes.
- **Built:** »Perlin Noise« (`perlin-noise`), in the catalog
  after Heckbert. 23 tasks, 13 code tasks in four languages (expected
  values from `bilder/cases.py`, the tasks written by `bilder/make_tasks.py`:
  edit the texts there), two shader tasks; 114 examples, all as expected in
  the Workspace image. Times: Ruby and Python 300 × 300 pixels in about
  1.5 s, Dart 400 × 400 in 0.2 s. Marble, clouds and corona use fixed
  frequencies and colours (in the starter: `MARBLE`, `SKY`, `CORONA`), so
  that the checks know the results. The teaser (`bilder/teaser.py`,
  numpy) shows the three side by side.
- **The example runner and GLSL:** `GlslCheck` reads
  `/workspace/<path>`; in the Workspace image, where `glslangValidator`
  exists, the examples' temporary folder was not there, and every shader
  failed to compile (the GLSL activity too: 11 failures). The local runner
  of `task_examples.rb` now maps `/workspace/` to the example's folder.
  Five examples of the GLSL activity still fail there: they are fragments
  (`text:` with a few lines), which pass the patterns but cannot compile on
  their own; open.
- **The Handbuch page »Prozedurale Texturen«** already shows Value Noise,
  octaves and marble in GLSL; the activity links it. Its sentence that
  Perlin put »directions instead of numbers« on the corners was corrected:
  the 1985 paper puts both.

## Reynolds (1987), the third activity (built, 7 December 2026)

Slug `boids`, JavaScript with a canvas only: the paper is about motion, so
it stays out of the still-picture rule (Ruby, Python, Dart), and a shader
does not fit (each boid needs its neighbours). Read from the paper (the
maintainer downloaded it):

- **The rules**, »in order of decreasing precedence«: Collision Avoidance,
  Velocity Matching, Flock Centering, in prose only; »nearby« is a zone
  around the boid, its sensitivity falling with distance; an early linear
  weighting gave a »bouncy« flock, the inverse square a natural one
  (Partridge's fish). A central force made a scattered flock converge on
  its centroid at once: flocking needs a localized view.
- **Arbitration:** a weighted average works »pretty well« but opposite
  requests cancel; Reynolds uses prioritized acceleration allocation:
  requests in order of priority into an accumulator until the sum of their
  magnitudes exceeds the maximum acceleration, the last one trimmed. The
  algorithm from prose that students build.
- **Our version, 2D,** in body lengths (the paper's unit): `neighbors`,
  `separation` (each neighbour pushes away with 1/d²), `alignment`
  (average velocity of the neighbours minus the own), `cohesion` (their
  centroid minus the own position), `truncate`, `combine` (Reynolds'
  allocation), `step` (velocity, speed limit, position, wrap around the
  edges: the paper's flocks fly in open space or a confined region; where
  the screen ends is ours to decide). The viewer animates the flock with
  sliders for the three strengths, a switch between Reynolds' allocation
  and a weighted average, the neighbourhood radius, and the global centre
  instead of the local one.
- **History, checked:** Reynolds at the Symbolics Graphics Division; 80
  boids, about 95 s a frame on a Lisp Machine, a ten-second test about
  eight hours; the first version in the ten days before SIGGRAPH '86;
  boids »exactly equivalent« to the 3D turtles of Logo (a link to the
  turtle activities). »Batman Returns« (1992) the first film, with
  modified versions of the original software, bats and penguins; »The
  Lion King« (1994) a wildebeest stampede (Reynolds' page). No award on
  his page: none on ours.
- **Built:** »Boids« (`boids`), in the catalog after
  Perlin. 17 tasks, 8 code tasks (`bilder/make_tasks.py`), 30 examples, all
  as expected. A text-only person box for Reynolds (no free photo on
  Commons), every sentence with a source. The teaser (`bilder/teaser.html`,
  rendered by `bilder/teaser.cjs` from e2e/) shows two flocks up close
  that merge into one, which then turns upwards, led by a goal (Reynolds'
  »migratory urge«) as a fourth, weakest wish: first a meeting point, then a
  point ahead that turns. The maintainer asked for one flow up close rather
  than four separate flocks, with a merge, closer framing.

## Beier and Neely (1992), the fourth activity (built, 7 December 2026)

»Morphing« (`morphing`), in Ruby, Python, Dart and JS,
then GLSL. Read from the paper (Princeton's copy): reverse mapping (3.1),
equations (1) to (4), the footnote on the distance to a directed segment,
the pseudocode for several lines, two ways to move lines (3.4), 720 × 486
with 100 lines in about 2 minutes on an SGI 4D25, ghosts, »Don't cross the
streams«, PDI using it for two years, the Plymouth Voyager project (nine
pairs of stills, three animator-weeks), live action for »Black or White«.

- Students write `uv`, `sourcePoint`, `distanceToLine`, `weight`,
  `warpPoint`, `interpolateLines`, `blend` (snake_case in Ruby and Python);
  given: vector helpers and `perpendicular([x, y]) = [-y, x]`. Extra:
  `interpolateLinePolar`, the paper's second way.
- Data (`bilder/data.py`): portraits 01 and 05 at 256 px and the 57 pairs
  of `src/scripts/journal-club/morph-lines.json` scaled to them. Runners:
  Ruby and Python at 128 px (about 7 s for a morph), Dart 256 px (0.6 s);
  JS viewer 256 px (about 1.4 s, recomputed when the slider is released).
- Shader: `morph.html`, an own page after the GLSL starter, loads the
  faces as textures and the lines as `uniform vec4 linesA[57]`; it uses the
  same header as `GlslCheck`, the shader declares its own uniforms, so the
  compile check works unchanged.
- Tasks from `bilder/make_tasks.py` (expected values from `stufen/morph.py`);
  82 examples, all as expected in the image. Teaser and the fade/morph
  comparison from `src/scripts/journal-club/morph-teaser.py`; a drawing of
  the paper's Figure 1 (`bilder/linienpaar.py`).
- A history box »Black or White« with the official video (VEVO) and
  sources. No person boxes for Beier and Neely: their birth years could not
  be verified, and the boxes are ordered by them; open for the maintainer.

## Hart (1996), the fifth activity (built, 7 December 2026)

»Sphere Tracing« (`sphere-tracing`), from Hart's manuscript of July 1994
(the maintainer downloaded it from ResearchGate; Springer's version is not
free). Still images in Ruby, Python, Dart and JS, then the scene as a GLSL
shader that moves. Requires »Perlin Noise« (the lava uses noise), not GLSL
(the maintainer, 7 December 2026): the activity »GLSL« already does ray
marching (a sphere, smooth minimum, soft shadows, the Menger sponge) and
cites Hart, but the paper activity stands on its own, its shader part the
first contact with ray marching on the GPU for those who come without it.

- **What students build** (the paper's numbering): the distances to sphere,
  plane and torus (Appendix A, Eq. 23, 24, 27); union, intersection and
  difference as min and max (Section 2.5, Eq. 16 to 18); `trace`, the loop of
  Figure 1; `normal` from six values of the distance (Section 4.1); light
  with a hard shadow (a second trace towards the light); `steps`, the
  »work image« of Figure 8 (where rays need many steps: at silhouettes);
  the superelliptic blend (Appendix D.2, Eq. 42 and 43); »Lava«, a sphere
  deformed by noise (Appendix F), divided by its Lipschitz bound (Theorem 1).
- **The blend is not a bound** (measured): in the page's scene it
  overestimates the distance by up to 20 %, so a step can jump through
  the surface. Hart says only that it gives at least 70 % of the distance.
  Inside the blend its gradient is a weighted mix of the two gradients, at
  most √2 long (the two pointing the same way); divided by √2 it is a bound
  (Theorem 1). A task asks for that number; »Wo das Paper schweigt«.
- **Noise** is given, in 3D, Perlin's way with the curve 3t² − 2t³; its
  slope measured in 200,000 samples stays below 2.3, the page takes 2.5 as
  its Lipschitz bound and says it was measured.
- **The teaser** (the maintainer chose it, 7 December 2026): three bodies
  in a row on a floor, each a part of the page: a sphere melted into a torus
  (the blend), a lava sphere (noise) and a sphere with a cube cut out
  (difference), a low camera at a slight angle, soft shadows, 3 × 3 rays per
  pixel; `bilder/teaser.py`, numpy, only the rays still on their way in each
  step. A first teaser rebuilt Hart's Figure 8 (three blended tori); the
  maintainer found it pale and its perspective unsatisfying. A render with
  the page's GLSL shader in a headless browser was too slow in software.
- **Was danach kam**, checked: Quílez's talk »Rendering Worlds with Two
  Triangles« (NVScene 2008, the slides), Shadertoy (February 2013, Pol
  Jeremias and Íñigo Quílez), his soft shadows (about 2010, his own caption),
  the smooth minimum (2011 or 2012 by his account, later optimised by Media
  Molecule for »Dreams«). No person box for Hart: no sources for a year of
  birth.
- **Extras**: soft shadows after Quílez, a scene of one's own. Twist
  (Appendix E) is left out: its Lipschitz formula is garbled in the scan of
  the manuscript.

## Efros and Freeman (2001), the sixth activity (built, 7 December 2026)

»Image Quilting« (`image-quilting`), from the authors' PDF on Efros's page
(six pages). Ruby, Python, Dart and JS; no shader: the blocks are placed
one after the other, each depending on those before it.

- **What students build** (the paper's numbering): random blocks
  (Figure 2a); the error in the overlap (L2 on pixel values, overlap 1/6 of
  the block); a block chosen at random among those within 1.1 × the best
  error (2.2); the minimum error boundary cut by dynamic programming,
  Equation (1), first on a small error surface; the whole quilt.
- **The goal: seamless textures.** The output wraps around like a torus:
  the last column's blocks also overlap the first column, the last row's
  the first row, with a cut there too, so the texture tiles without a seam
  (for a game, a website background). The paper does not do this; it goes
  into »Wo das Paper schweigt«. Prototyped: no seam where four tiles meet.
- **No texture transfer.** Section 3 (Feynman in rice) is told on the page,
  not built: portraits from coffee and rice were tried at length (Grace
  Hopper, Alan Turing, Katherine Johnson; several coffee photos; equalised
  and contrast-boosted correspondence maps, four passes) and never looked
  convincing; the maintainer decided against it.
- **Speed:** the candidates are every second position (`STRIDE = 2`), the
  samples 120 pixels wide: a quilt of the wall takes about 7 s in Python,
  6 s in Ruby, 0.3 s in Dart, 0.24 s in JS (measured).
- **The same random numbers in every language:** a Park–Miller generator
  (`seed`, `pick`) in the given part, so the checks of `quilt` and
  `quilt_seamless` compare whole rows of pixels, computed by the Python
  solution; all four solutions give the same quilt (compared by hash).
- **The corner:** the paper only says the two paths »meet in the middle«;
  a pixel comes from the new block when it lies behind both cuts.
- **Stages for teachers:** `stufen/quilting-whole` (quilt with whole blocks,
  Figure 2 b), `stufen/quilting-cut` (with the cut), `stufen/quilting`
  (seamless), written by `bilder/starter.py` from the solution. The task
  »Der Quilt« accepts whole blocks and the cut (it checks only the top row
  of blocks outside the strips); »Entlang des Schnitts« needs the cut.
- **No person boxes:** no free photo of Efros or Freeman on Commons.
- **The card:** three bands (bricks, pebbles, coffee), each starting with
  the photo and continued to the right of a thin line with blocks from that
  photo alone.
- **Photos** (Wikimedia Commons, free): pebbles (Quim Gil, CC0), a brick
  wall (Tupungato, CC BY 3.0), coffee beans (»Roasted coffee beans
  (14562943389)«, Andreas Poike, CC BY 2.0).

## Pérez, Gangnet and Blake (2003), the seventh activity (built, 7 December 2026)

»Poisson Image Editing« (`poisson-image-editing`), from ACM (open access,
[10.1145/882262.882269](https://doi.org/10.1145/882262.882269); six pages).
Ruby, Python, Dart and JS; no shader (decided with the maintainer, 7 December
2026): Gauss–Seidel updates one pixel after the other, on the graphics chip
it would need Jacobi with two textures in turn, much machinery for this paper.

- **What students build:** the neighbours N_p, one Gauss–Seidel sweep of
  Equation (7) with the right-hand side b (the membrane, Equation 2, is
  b = 0), sweeps until no pixel changes by `LIMIT` = 0.01 any more, the hole
  filled with the membrane (the moon vanishes from a plain sky, an ice floe
  leaves a blurred patch: the paper's reason for a guidance field); the
  discrete Laplacian of the source, seamless cloning (Equations 9 and 10):
  water from 50 pixels beside the floe (concealment, Figure 2; 50 continued
  the reflections best of six shifts tried) and the balloon in the
  sunset sky; over-relaxation (the paper's »Gauss-Seidel iteration with
  successive overrelaxation«): 997 sweeps with ω = 1, 108 with 1.9, more
  again with 1.95 (measured, the balloon, Python 7.8 s against 1.2 s); mixed
  gradients (Equation 13): text on a brick wall, Figure 6; selection editing
  (Section 4): a phone box in colour in a grey street (Figure 11) and a
  tileable texture (Figure 12) from the coffee beans of »Image Quilting«:
  the pebbles repeated two by two showed hardly an edge, so the comparison
  said nothing; the coffee beans show edges, and after `tileable` a soft
  strip where the border is the mean of two rows (told on the page, with a
  pointer back to Image Quilting). Texture flattening, illumination changes
  and recolouring are only told.
- **Where the paper is silent:** when to stop iterating; values outside 0 to
  255 (clamped); the tile: the paper sets north and south to the mean of
  both, but the corners touch no pixel of Ω, and the tile must drop its last
  row and column, which equal the first.
- **Why the balloon turns red** when everything but it goes grey: cloning
  keeps differences, and the deep blue sky becoming grey shifts the inside by
  (+70, −10, −90). Figure 11 works because green leaves are barely
  saturated. Kept as a puzzle in »Üben und knobeln«; the decolouring itself
  uses the phone box, whose street is grey already.
- **Checks with exact numbers:** the checks compare floats exactly (Dart
  within 1e-9), so the cases use whole numbers away from the border, where
  one or two sweeps give multiples of a power of ¼, exact in any order of
  adding; ω = 1.5 in the checks, not 1.9; after a whole solve only rounded
  pixels. `fill` and `clone` must give the same pixels with ω = 1 and with
  `OMEGA`, so their checks pass before and after the chapter on
  over-relaxation (asserted in the generator).
- **Checks found by search:** after a whole solve the stopping rule leaves
  errors up to about 0.03, and different ω leave different ones; the masks
  of the picture checks were searched so that every checked value lies at
  least 0.1 from a half for every ω from 1 to 1.95 (`fill` and `clone` on
  `box(12, 10, 1, 1, 5, 5)`, the tile on a 7 × 7 picture).
- **Formulas** in the page's text with KaTeX (`\\(`…`\\)`, Equation (7)
  displayed); `\ast` instead of `*` in formulas, so that Markdown sees no
  emphasis.
- **Person box** for Andrew Blake (photo Ed Miller, 2014, CC BY-SA 4.0); no
  free photos of Pérez and Gangnet. **History box** »Healing Brush«: the
  paper did not know how Photoshop 7's tool worked; Todor Georgiev (Adobe)
  published it in 2004, a fourth-order equation, and calls Poisson Editing a
  similar algorithm (his paper from GIMP's server). OpenCV has
  `seamlessClone` since 3.0 (2015), citing the paper (checked in the
  sources and the 3.0.0 tag).
- **Photos** (Wikimedia Commons, free): the glacier lake Jökulsárlón (Kenny
  Muir, CC BY 2.0), a hot-air balloon with the moon (Tomascastelazo, CC BY-SA
  3.0), a phone box in Chester (David Hillas, Geograph, CC BY-SA 2.0), the
  brick wall and the coffee beans of »Image Quilting«; the text is
  generated.
- **The card:** the lake at sunset with the same balloon twice: on the left
  pasted with the blue sky around it, on the right cloned, pink in the light
  of the sunset.

## Avidan and Shamir (2007), the eighth activity (built, 8 December 2026)

»Seam Carving« (`seam-carving`), from ACM ([10.1145/1276377.1276390](https://doi.org/10.1145/1276377.1276390);
nine pages). Ruby, Python, Dart and JS; no shader: every seam depends on the
picture the one before left. The last paper: the page explains less and sends
students into the paper more often.

- **What students build** (the paper's numbering): the energy e1, Equation
  (1), with `difference` over the three channels (in the last column the
  left neighbour, in the last row the one above); two strategies of Figure 2
  (whole columns of least energy, the cheapest pixels of each row: the tower
  falls apart in streaks); the cumulative M and the way back (the same as
  `cumulative` and `cut` in Image Quilting, over the whole picture);
  removing a seam from any grid, `carve` (Section 4.1, 112 seams, 256 to 144
  pixels), horizontal seams by transposing; removing an object (4.6): the
  radio mast left of the lighthouse, `REMOVE` = −1,000,000, gone after 8
  seams; the first k seams in the original columns (a grid of column numbers
  carved along with the picture); widening (4.3) by doubling them, then the
  picture without the mast widened back to its size (Figure 12); the index
  map of Section 5 (the first 128 seams, the rest 128) and `resize`, shown by
  `multisize.html`, a page with a frame to drag and a slider, the picture
  from the index map above, scaled below.
- **Beyond the paper: forward energy** (Rubinstein, Shamir and Avidan,
  »Improved Seam Carving for Video Retargeting«, SIGGRAPH 2008, Section 5.1,
  read in the authors' copy at MIT): with e1 the left edge of the tower steps
  out above the clouds after 112 seams (not yet after 80 on a 240-pixel
  photo); with forward energy it stays straight. The costs C_L, C_U, C_R in a
  drawing after their Figure 7 (letters a to e around p).
- **Where both papers are silent:** ties (always the left column); the
  border of e1; widening (4.3 averages with left and right, Section 5 keeps
  the seam; ours keeps the pixel and inserts the rounded mean with its right
  neighbour); for forward energy the first row (C_U), the border (a pixel
  outside is replaced by the pixel itself) and the way back (the same sums as
  M). With »outside counts 0« a seam along the left border costs nothing and
  the program eats the picture from the side, into the tower (tried; a
  reflection asks for it).
- **Checks with exact numbers:** every value is a whole number. The sample
  pictures of Poisson put every seam into column 0; the formulas here were
  searched so that the seams wind through the middle and forward energy finds
  another seam than e1 (asserted in the generator). 215 examples, the stages
  `seam-narrow` (up to `carve_height`) and `seam-insert` (up to `resize`)
  tell the chapters apart.
- **Speed** (measured): `narrow` Python 2.8 s, Ruby 3.4 s, Dart 0.5 s;
  `forward` Python 6.4 s, Ruby 6.5 s, Dart 0.3 s; `index` Python 3.1 s.
- **The card:** the lighthouse (from 24 % to 95.5 % of the photo's width,
  960 × 900) with the first 80 of 330 forward-energy seams in red, and the
  photo after all 330. `bilder/teaser.py` computes it with numpy after the
  rules of the solution and checks first that both choose the same seams.
- **No person boxes:** no free photos of Avidan or Shamir on Commons.
  **History box** »Content-Aware Scale«: Avidan at Adobe in the 2008 paper,
  Adobe's non-exclusive licence from MERL and Photoshop CS4 (Wikipedia, a
  review of November 2008 with the protection of skin tones), GIMP's Liquid
  Rescale and ImageMagick's `-liquid-rescale`. Adobe's help page answers 403
  to scripts: for the maintainer to check in a browser.
- **Photo** (Wikimedia Commons): the lighthouse of De Cocksdorp on Texel,
  Dietmar Rabich, 2026, CC BY-SA 4.0.

## The arc of every activity

The same eight parts each time; the guidance gets thinner from paper to
paper.

1. **Der Fund:** the result first (a video, a picture), then the question
   how it is done.
2. **Vor dem Lesen:** a prediction: how would you solve it?
3. **Erster Durchgang** (about ten minutes): abstract, figures,
   conclusion. Which problem, which idea, which result?
4. **Zweiter Durchgang:** the method, with tasks; what gives an answer
   away comes after the task.
5. **Nachbauen:** »Jetzt bist du dran«, small functions first, tips in
   steps, checks of behaviour.
6. **Wo das Paper schweigt:** decisions the paper leaves open (the border
   of the picture, the parameters); students decide and give reasons.
7. **Was danach kam:** who built on it, where it runs today (GIF,
   Photoshop, OpenCV, Shadertoy), how often it is cited.
8. **Steckbrief:** problem, idea, result, limitation in four sentences.

The chapters of every page (the maintainer, 7 December 2026): »Der Fund«,
»Das Paper«, »Einrichten«, then the method in chapters grouped into
sections (`###`, so that the table of contents is not flat), then the
common chapter »Das Paper und was danach kam« with the sections »Wo das
Paper schweigt« and »Was danach kam« (and the parts of the paper that are
only told, like texture transfer), then »Üben und knobeln« and »Wie geht es
weiter?«.

Discussion questions for the session in class (the paper’s limits; would
it be accepted today?) go into the teacher note.

Every activity has person boxes for the authors and the paper as a box
with its venue; the paper is read in English, with a short glossary.

## The Handbuch page »Ein Paper lesen«

Every activity links to it: the parts of a paper; the three passes after
S. Keshav, »How to Read a Paper« (ACM SIGCOMM Computer Communication
Review 37(3), 2007, [10.1145/1273445.1273458](https://doi.org/10.1145/1273445.1273458);
two pages, read alongside the first paper); conferences and journals,
peer review, what SIGGRAPH is; finding papers (ACM Digital Library, arXiv,
Google Scholar and »Zitiert von«); citing; reading English technical
texts.

## Portraits

Generated with ChatGPT, so that no personality rights stand in the way of
morphing anyone into anyone; the page says they are generated. Students’
own photos only in their own Workspace and only of people who agree,
never in examples or checks; the teacher note says so. The checks test
the mapping on small test pictures, not on photos.

The prompt (one picture per message, all in one chat):

```text
Photorealistic studio portrait for an image morphing exercise. Square image, 1024 × 1024 pixels.

Framing, identical for a whole series:
- Strictly frontal view, head straight, looking directly into the camera, not tilted or turned.
- Head and top of the shoulders. The face fills about 40 % of the image width.
- The pupils lie on a horizontal line at 42 % of the image height from the top, centred horizontally.
- The chin ends at about 72 % of the image height.

Expression: neutral, mouth closed, a faint relaxed smile at most.
Light: soft, even studio light from the front, no hard shadows, no rim light.
Background: plain mid-grey (#8a8d91), no gradient, no texture.
Clothing: a plain round-neck top in one solid colour.
No glasses, no hat, no jewellery, no make-up effects. Hair must not cover the eyes, eyebrows or the outline of the face.
No text, no watermark, no frame. Not a real or famous person.

Person: [DESCRIPTION]
```

Every further message: »Same series: exactly the same framing, eye
height, face size, light, grey background and expression as the previous
portrait. Only the person changes. Person: …«

Ten people: a girl of about 15 (East Asian), a man of about 70 (Northern
European, white beard), a woman of about 30 (West African), a boy of about
16 (South Asian), a woman of about 80 (Mediterranean, bun), a man of about
25 (Latin American, stubble), a woman of about 45 (Middle Eastern), a man
of about 40 (East African, shaved head), a girl of about 12 (Northern
European, freckles), a man of about 55 (Southeast Asian). All ten done on
6 December 2026, in `src/static/journal-club/portraits/portrait-01.jpg` to
`-10.jpg` (JPEG, quality 92, in the order of the list); eyes at 39 to 43 %
of the height, chins at 70 to 74 %. They are for morphing only (the
maintainer, 6 December 2026); other papers take real photos with a free
licence.

### The morph teaser (decided with the maintainer, 6 December 2026)

- **The portraits are not changed before the morph**; the lines do the
  matching. Pre-aligned photos would let a plain cross-fade nearly work,
  and the point of the paper would be lost. Only the layout of the card
  crops and scales each panel, so that the eyes and the bottom of the
  collar sit at the same height in all three.
- **A pair with a big difference**, as in the video: the girl of 15
  (01) and the woman of 80 (05). Two bald, bearded men morphed cleanly but
  were not impressive.
- **Lines along every contour of either picture**: the outline of the
  hair with the bun (its partners on the girl’s head, so that her hair
  grows into a half bun instead of the bun fading in), the hairline, the
  upper and lower lids, the collar and the seam below its rib, the back of
  the collar above the shoulders. 57 pairs, measured on close-ups and
  partly from the colours (skin against shirt).
- **What lines cannot do:** the girl’s ponytail has nothing in the other
  picture to be bent into; lines can only narrow it and tuck it behind the
  neck, half of it stays visible halfway. A limit for »Wo das Paper
  schweigt«, with the choice of the pair and the care at strong edges.
- `src/scripts/journal-club/morph-teaser.py` makes the card, with
  `--compare` the halfway picture only cross-faded beside bent and
  cross-faded (two pairs of eyes, two mouths against one face: for the
  page, after »Vor dem Lesen«), with `--lines` the lines on both portraits;
  the pairs, each with a name, in `morph-lines.json` beside it. The
  constants are a = 4, b = 2, p = 0.5.

## Technical

- **Languages:** see »Decided«: Ruby, Python, Dart and JavaScript for
  still pictures, then GLSL and WebGL where a paper leads there (Perlin's
  moving textures, Beier–Neely's last step, Hart). Boids move, so they
  stay in JavaScript with a canvas.
- **Cards and series row:** a `series:` in `sections.yaml` shows one card
  (the first member’s) and a row of all members over each page. The
  series wants all eight cards with their teasers *and* the row: a change
  in the code, not yet looked at.
- **Teasers from our own implementations**, rendered at full size by the
  code of the page, never pictures from the papers; 16:9 like every card.
  Seam carving uses a free photo of a lighthouse (people on a beach did
  not work: seams run through the beach chairs). Still open: a murmuration
  photo with a free licence (Wikimedia Commons) for Reynolds.
- Every activity: `curriculum:` (docs/lehrplan.md), `topics:`, a teacher
  note, `task-examples.yaml`; the /lehrplan graph is laid out again when
  the section enters the catalog.

## Steps

1. Heckbert, Perlin, Reynolds and Beier–Neely built, reviewed by the
   maintainer and deployed (7 December 2026).
2. Hart (sphere tracing, 1996) and Efros–Freeman (image quilting, 2001)
   built; the maintainer looks at them.
3. Pérez, Gangnet and Blake, »Poisson Image Editing« (2003): built; the
   maintainer looks at it.
4. Avidan and Shamir, »Seam Carving« (2007): built, the last of the eight;
   the maintainer looks at it.

## Open

- The name of the section: »Journal Club« is the working name and the term
  used at universities. The titles of the activities are decided: the
  technical term.
- How much of each paper is quoted on the page (short quotes with the
  source are allowed; the paper itself is linked, not hosted).
