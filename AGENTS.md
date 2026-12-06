# AGENTS.md — Hackschule Workspace

A browser-based development environment for computer science lessons:
students get VS Code (code-server) in a container, plus a website with
activities, a Handbuch and tasks the Workspace checks itself. Content and
user-facing text are German; code and these notes are English.

## Where things are

| Path | What |
| --- | --- |
| `src/content/<slug>/<slug>.md` | an activity: page, `tasks.yaml`, `task-examples.yaml` (what each check must accept and reject), `lehrkraft.md` (teacher note), pictures, example files |
| `src/content/reference/<slug>/` | a Handbuch page; parts marked `<!-- part: name -->` … `<!-- /part -->`, included with `_include(slug#part)` |
| `src/content/sections.yaml`, `reference/sections.yaml` | the catalogs |
| `src/ruby/main.rb`, `src/ruby/include/` | the Sinatra app; content is read on every request in development; who may do what is in `include/access.rb` |
| `src/static/` | CSS, JS, page template (`_template.html`) |
| `src/tutorial-screenshots/` | the screenshot and video generator (its own service) |
| `docker/code/` | the student Workspace image |
| `e2e/` | Playwright tests; read [e2e/AGENTS.md](e2e/AGENTS.md) before writing one |

The development site is `http://workspace.test:8030`; log in with any admin
address from `credentials.rb` and the code `123456`.

## Documentation

- [README.md](README.md): what the Workspace is, installation
- [docs/entwicklung.md](docs/entwicklung.md): what to rebuild after a change, tests, screenshots, extensions, image
- [docs/aktivitaet-schreiben.md](docs/aktivitaet-schreiben.md): writing an activity, with a template in `docs/vorlage-aktivitaet/`
- [docs/didaktik.md](docs/didaktik.md): how activities make students think instead of copy, and the decisions
  behind it (»Jetzt bist du dran«, changes instead of whole files, checks of behaviour, predictions, tips in steps)
- [docs/aufgaben.md](docs/aufgaben.md): every meta field, task type and placeholder
- [docs/datenschutz.md](docs/datenschutz.md): Impressum, Datenschutzerklärung, the documents for the school, deleting accounts;
  change `src/ruby/include/privacy.rb` whenever what is stored changes
- [docs/handoff-datenschutz.md](docs/handoff-datenschutz.md): the state of data protection for the next session:
  the transition period up to 12 April 2027, the legal situation in Berlin with sources, the ways a school
  may use the Workspace, what the DSB and the maintainer still have to decide
- [docs/widgets.md](docs/widgets.md): how the step-by-step widgets look, move and are built (the AVL tree is the model)
- [docs/teacher-access.md](docs/teacher-access.md): roles, groups, the roster import, /personen, what teachers see,
  the meeting point (»Treffpunkt«), the Git server of the groups and why it is SSH
- [docs/test-workspace-packages.md](docs/test-workspace-packages.md): Workspace packages for Leistungsüberprüfungen
- [docs/katas.md](docs/katas.md): Katas (code typed into a card; check types `function`, `pip`,
  `tests`), Pip unter Funkelbach in three parts: what exists, the maintainer's decisions and why, what is open
- [docs/lehrplan.md](docs/lehrplan.md): the `curriculum:` line every activity carries for teachers:
  its form and the only names allowed, from the Berlin-Brandenburg curricula
- [docs/bundeslaender.md](docs/bundeslaender.md): the curricula of other states: topics per
  activity (`topics:`), one plan per file in `src/content/curricula/`, the teacher's state in the profile;
  Baden-Württemberg as a draft for a teacher there to check
- [docs/plan-lehrplan-luecken.md](docs/plan-lehrplan-luecken.md): the names of the curricula still
  missing something (Urheberrecht, Rechnergenerationen, manipulated pictures, Ergonomie), and the
  decisions made while filling the others
- [docs/dart-java.md](docs/dart-java.md): where Dart and Java are offered (all Katas and Pip,
  Textadventure, Prüfziffern, Laufzeit, Supermarkt, Nebenläufigkeit), the pattern for giving a page
  both, what is open (checks in a real Workspace, a whole class on the Java Katas, the own switch,
  the next activities)
- `/picture-rights` (`src/ruby/include/picture_rights.rb`, `src/content/picture-rights.yaml`): pictures that are
  someone else's without a free licence, with a letter asking for permission; off the pages until granted
- [docs/plan-audio-effects.md](docs/plan-audio-effects.md): the plan behind »Audioeffekte« (built,
  in the catalog after »Audio komprimieren«): the effects, the songs and the decisions
- [docs/plan-audio-video.md](docs/plan-audio-video.md): the plan behind »Audio komprimieren« and
  »Video komprimieren«, both built and in the catalog: from uncompressed data to Opus and AV2, with
  history, widgets and tasks; numpy, ffmpeg and Pillow in the image; the decisions
- [docs/plan-textverarbeitung.md](docs/plan-textverarbeitung.md): the section Office: documents from
  Word, LibreOffice or Nextcloud Office uploaded to a card, read by the service `office`, checked and
  marked on the student's own page; the ten word processing sheets built, the last the student's own
  article with a spell check; what is open
- [docs/plan-tabellenkalkulation.md](docs/plan-tabellenkalkulation.md): the seven spreadsheet sheets
  (Calc, Excel, Nextcloud Office), all built, each with »Üben und knobeln«; how the check reads a
  workbook and recalculates it, the rules, the decisions
- [docs/plan-praesentationen.md](docs/plan-praesentationen.md): presentations, shelved after sheet 1
  (`good-slides`, built and listed nowhere): the planned sheets, the check's rules for slides
- [docs/plan-barrierefreiheit.md](docs/plan-barrierefreiheit.md): an activity planned, not built: a
  website full of barriers that students use as others do, then fix chapter by chapter (alt texts,
  labels, buttons, contrast as a function of their own, structure, focus), with the new checks it needs
- [docs/plan-journal-club.md](docs/plan-journal-club.md): the section »Journal Club«, planned, not built:
  eight classic graphics papers (Heckbert 1982 to seam carving 2007) read in the original and built in
  JavaScript, guidance thinning from paper to paper; access to each paper, the arc of an activity, the
  generated portraits for morphing, the decisions
- [docs/plan-telefonspiel.md](docs/plan-telefonspiel.md): the Telefonspiel, a game behind a real phone
  number: the old Hackschule's version and why it was flaky, the decisions (Asterisk with any SIP trunk,
  several languages, one number for many games and calls), the protocol, the steps
- [docs/etiketten.md](docs/etiketten.md): the label printer for the Tag der offenen Tür: visitors draw a label
  (`/etiketten`, QR code, no account), a script on a laptop at school fetches it and prints by USB
- [docs/checkliste.md](docs/checkliste.md): every rule an activity must meet, why, and what checks it;
  go through it for every new or changed activity. `src/scripts/audit-activities.rb` counts the countable part
- [src/tutorial-screenshots/README.md](src/tutorial-screenshots/README.md): the recipe language for generated pictures
- [docs/review.md](docs/review.md): the reading of every page for spoilers, wording, hard passages and
  wrong claims: which pages are done (date, commit), what was found, illustrations proposed
- [CHANGELOG.md](CHANGELOG.md): per release, what an operator of another installation must know
- [TODO.md](TODO.md): direction and open work; delete what is done instead of ticking it off

## Rules for content

[docs/checkliste.md](docs/checkliste.md) holds every rule for activities and
Handbuch pages, with the reason and what checks it; go through it for every
new or changed page, and add a rule there when the maintainer gives one (with
a test where a grep can check it, `wording_test.rb`). The ones broken most
often:

- Names in code are English; German prose keeps English technical terms
  (Handshake, String, Stack, Queue). »Index«, not »Stelle«; no »Ding«.
- Drawings are SVG on the page (`src='x.svg'`, never a WebP made from one);
  `src/scripts/render-svg.rb x.svg` embeds their fonts and writes
  `x-dark.svg`. Drawing tools run in Docker (`src/scripts/drawings`,
  docs/entwicklung.md »Zeichnungen«), never on the host.
- Screenshots come from recipes (`<!-- tutorial-screenshot -->`), rendered
  with `src/scripts/recreate-screenshots.rb PAGE`; look at every new picture.
- Tables are HTML, icons are Bootstrap Icons, every picture has an `alt`
  text, pictures side by side are a gallery, every code block names its
  language.
- A task's answer is not on the page before it; what gives a prediction away
  goes after it (`<!-- after: id -->`). Students write small functions first
  (»Jetzt bist du dran«), with tips in steps; try boxes say what to watch for.
- Activities of a hidden section are never named or linked outside it; only
  its `entrance:` (a public activity, `sections.yaml`) links to the first.
- The /lehrplan graph is laid out once in development and stored: whenever an
  activity is added, removed or renamed, its `requires:` changes or
  `sections.yaml` changes, run `src/scripts/curriculum-graph.rb` on the host
  (about 3 minutes, in the background) and commit
  `src/ruby/include/curriculum-graph.json` with the change.

## Working on the code

- Never touch the backups: no borgmatic, no `docker system prune`, no
  cleanup on the machine without asking first; production dumps never go
  into the repository.
- Run renders, Playwright and anything longer than a minute in the
  background and keep working. Run scripts you write (generators,
  searches, simulations) as `(ulimit -v 4000000; timeout 120 …)`, give every
  loop a bound, and run every heavy command (Playwright, task examples,
  compiling) in a scope of its own with a memory limit
  (`systemd-run --user --scope -q -p MemoryMax=6G …`), so that a runaway
  job is killed alone. At most three agents that execute code at once. The
  machine froze three times before (an unbounded loop; three agents running
  C checks beside a Playwright run); since then it has an early OOM killer
  (earlyoom at 5 % free memory) and compressed swap in RAM (zram).
- The development site serves the branch that is checked out, and the
  maintainer reviews it live: stack new work on the newest branch instead of
  checking out an older one.
- Never claim that something comes back, restores or recreates itself
  (»legt es wieder an«, »von selbst«, »jederzeit«) unless the code that
  does it has been read or the behaviour tested. Otherwise say what the
  person has to do, and under which conditions it works. When unsure,
  offer less: an unticked box, a question instead of an answer.
- A new or changed check gets examples in `task-examples.yaml` (docs/aufgaben.md,
  »Beispiele für die Prüfungen«): a solution it must accept, a starting point it
  must reject.
- Run the Ruby tests in the Ruby container, which has the gems the pages
  need (`./config.rb exec ruby bash -c 'for f in test/*_test.rb; do echo "$f: $(ruby "$f" 2>&1 | tail -1)"; done'`);
  outside it, only those without nokogiri, redcarpet or rouge run, and only
  with `LANG=C.UTF-8` (docs/entwicklung.md, »Tests«). For the generator,
  `node --test src/tutorial-screenshots/test/*.test.js`.
- Every `/include` file a page loads gets the cache buster in both parts,
  `x.js?#{CACHE_BUSTER}#{DEVELOPMENT ? Time.now.to_i : nil}`: fixed in
  production (a new address with each start of the server), fresh with each
  request in development, because nginx lets browsers keep `/include/*`
  forever. Scripts in an activity's Markdown get it by themselves
  (`content_pipeline.rb`); `cache_buster_test.rb` checks the rest.
- After a change to `src/tutorial-screenshots/server.js`, rebuild the service:
  `./config.rb build tutorial_screenshots && ./config.rb up -d tutorial_screenshots`.
- CHANGELOG: a short German line under »Unreleased« only for what an
  operator of another installation must know (new or changed values in
  `credentials.rb`, migrations or steps on update, features that start
  switched off, changes to what is stored); not every change. A line that
  needs a step on update starts with »Handgriff:«.

## Git

- Each feature gets a branch of its own from `main`; commit in coherent
  pieces. A feature goes into `main` only when it is complete and tested
  (its Ruby tests, its e2e, a look on the development site), and only when
  the maintainer asks; then it is deployed, so `main` is what runs on
  workspace.hackschule.de. An urgent fix (security, something broken in
  production) gets a branch of its own and goes into `main` and production
  at once. The development site shows the branch that is checked out: while
  the maintainer still reviews one live, ask before switching to another.
- No real names of people in commits, docs, tests or plans: name the role;
  real names and addresses belong in `credentials.rb` only.
- Releases are monthly (CHANGELOG header): on the 1st, `main` gets a tag of
  year and month (`2026.12`), »Unreleased« becomes that month's section and a
  fresh »Unreleased« goes on top; a fix other installations need within the
  month gets `2026.12.1`. Made when the maintainer asks; the first session
  of a month offers it. Lines that need a step on update start with
  »Handgriff:«.
- Other repositories (starter templates such as `specht/raylib-starter`, the
  2D Game Studio) get a patch for `git am`, checked with `git apply --check`;
  never commit or push there directly. Exceptions the maintainer allowed:
  `specht/routenplaner-starter`, `specht/backrooms-starter` and the datasets
  in `specht/workspace-files` (`src/scripts/publish-datasets.rb … --push`)
  are committed and pushed directly.
