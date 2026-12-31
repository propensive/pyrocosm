# Pyrocosm: design and roadmap

Pyrocosm is a Soundness-based UI layer with one semantic model that renders to the terminal
(via Ultimatum) and to the web (via Honeycomb, Graffiti and one generic script over WebSockets),
so that Flame, Fume, Fury and Fluence are written **without any reference to a terminal or a
browser**. The same interface description renders as a TUI board *and* as a genuine web
dashboard, not as a terminal drawn into a browser.

## Why

Each application renders its own UI today. Flame has a terminal client (Ultimatum panes and
escapade) and a separate web client: several hundred lines of hand-written JavaScript over a
bespoke JSON protocol. Fume has a semantic report document (`fume.Doc`) with one terminal
renderer and a live board, and no web UI. Fury renders through a `FrontEnd` trait; Fluence emits
HTML directly. None shares an appearance, and adding a web UI to any of them means writing
JavaScript.

## Principles

1. **Semantic, not presentational.** The model says *what* something is (a keystroke, a
   duration, a failure, a dependency graph, a navigation panel), never how it looks or where it
   sits. Appearance lives in the two renderers and one shared palette.
2. **Three levels, strictly layered.** `Inline` ⊂ `Block` ⊂ `Interface`. Inline and Block
   values are pure, immutable data. Only `Interface` knows about liveness and interaction.
3. **Arrangement belongs to the renderer.** The interface level describes panels by *role*,
   *priority* and *relationship*; each renderer has its own solver that arranges them for the
   space it has. The model may carry *hints*, including hints only one renderer understands,
   but never instructions.
4. **Each medium is idiomatic.** The web uses cards, sidebars, sticky toolbars, disclosure,
   hover detail, real tables and SVG; the terminal uses panes, borders, focus rings and glyphs.
   Consistency comes from the shared palette, typographic scale, glyph vocabulary and semantic
   mapping, not from one medium imitating the other.
5. **The application is a server.** State and logic run on the JVM; a browser is a remote
   display, exactly as the terminal is. Several browser tabs, or a terminal and a browser, can
   watch the same Fume run.
6. **Reuse Soundness vocabularies**: `clavichord.Keypress`, `quantitative.Quantity`,
   `acyclicity.Dag`, `punctuation.Markdown`, `delicious.Markup`, `archimedes.Math` (Ergo),
   `digression.StackTrace`, `dissonance.Diff`, and graffiti's page features on the web.

## The model (`src/model`)

Every dependency of the model is Scala.js-capable, so it can later cross-compile for a
browser-side renderer. Two types are defined here rather than reused for that reason:

- `Token`/`Token.Accent` mirror harlequin's, because harlequin needs the compiler and is
  JVM-only. Highlighting happens at exhibition time; the model carries its result. The
  `compiler` module (JVM-only) bridges harlequin's `SourceCode` and delicious's diagnostic
  `Markup` into the model.
- `Status`/`Standing` mirror ultimatum's gauge statuses, so the model does not pull in the
  terminal stack. The terminal renderer converts.

### Wire form

TEL is the model's codec: `Inline` and `Block` carry anchored `Tel.Encodable`/`Tel.Decodable`
givens in their companions (derived in a sibling `Codecs` object; see below), so a value
serialises from any package, and BinTEL serves every JVM-to-JVM transport. JSON, if used at all,
is an edge detail of the web frontend. Several model shapes follow from being serialisable:

- Handles (`Action`, `Input`, `Choice`, `Toggle`) are case classes with a process-unique id, so
  they are plain values: an event naming one decodes to an equal handle and matches by equality.
  A frontend still validates incoming ids against those it has issued.
- `Inline.Amount(value, units)` captures a `Quantity`'s type-level units as text when the phrase
  is built (`Amount.of`), since a generic `Quantity` cannot be decoded.
- `Block.Graph(vertices, edges)` with `Graph.of(dag)` and `Graph#dag` for acyclicity's
  operations; `Status.Elapsed(seconds)` with `Elapsed.of(duration)`.
- A table cell and a code line are records (`Block.Cell`, `Block.Line`), not `List[List[_]]`: a
  repeated TEL field cannot nest, so nested lists flatten on the wire.
- `Keypress` and `Math` are scalars: clavichord's rendering (`[⌃]+[C]`, parsed back by
  `Keypresses.parse`, a candidate for clavichord itself) and Ergo shorthand.
- Every singleton-only enum (`Tone`, `Glyph`, `Standing`, accents, alignments, note styles,
  chart kinds, sizings) has a scalar codec keyed by its kebab-cased case name. This is nicer TEL
  than a nested select, and it sidesteps a compiler problem: deriving a `Tel.Decodable` for a
  sum with a singleton case fails under capture checking when the derivation is anchored to a
  `given` or `val` (propensive/soundness#1972), in an order-sensitive way. For the same reason
  the lone singleton cases `Inline.Break`, `Block.Rule` and `Status.Indeterminate` are fieldless
  products for now, and the derivations run in a sibling object with the companions holding
  only aliases.
- The model is written as BinTEL under the schema derived from its type (`value.bintel`), so
  every type with a hand-written codec declares the schema of what that codec writes: a scalar
  for the singleton enums, `Keypress` and `Math`, and a figure's snapshot for `Figure`. The
  sums (`Inline`, `Block`, `Destination`, `Status`, `Transition.Kind`) are typed at a member
  position as TEL's specification types a sum there — a struct holding a `SelectRef` — where
  stratiform's derivation writes a `Reference`, which is invalid (E217); that wrapping goes once
  stratiform derives the member form itself (propensive/soundness#2319). Each sum's derivation
  is an object of its own (`pyrocosm_schemas.scala`), as two in one class exceed a class's size.

### Inline

`Textual`, `Phrase`, `Emphasis` (one kind), `Toned(tone, …)`, `Snippet(language, tokens)`,
`Keystroke(keypress)`, `Link(External | Internal(action) | Local(path, fragment), …)`, `Math`,
`Symbol(glyph)`, `Reference(id)`, `Amount(value, units)`, `Numeral(value, precision)`,
`Annotated(content, note)` (a phrase with a note shown on demand: a tooltip on the web, the
content alone in a terminal), `Swatch(colour)` (a small square of a colour, set in the line
beside the text which names it: wherever a particular colour is meant, it is shown so — a
`Chromatic` value's `Presentable` is its swatch and its hexadecimal, and a Markdown code span
such as `#ff8800` gains one), `Break`.

`Snippet` and `Numeral` were `Code` and `Figure`, renamed apart from `Block.Code` and
`Block.Figure`: a TEL schema has one namespace of definition names, and stratiform names a
derived definition by the type's simple name, so two types of one name cannot both be in it
(propensive/soundness#2319).

A `Local` destination is a page of the application by its root-absolute path, and a place on
it: stable across processes, as an action's handle is not, so it can be bookmarked and opened
directly. A `Token` may carry one too, so that an identifier in a signature links to what it
names; an `Item` and a `TreeNode` may lead to one instead of acting. A `chained` token continues
the qualified name the tokens before it began, so that `com.example.Foo` is three links, and the
web renderer nests each linked segment's prefix around it (`pyro-qualified`), as Amok's API pages
did: pointing at `example` underlines `com.example`, and at `Foo`, the whole name.

`Tone` (Success, Failure, Warning, Muted, Accent, Info) and `Glyph` are the semantic hooks that
replace direct use of colours, weights and box characters.

### Block

`Deck` holds slides (`Leaf`s of blocks) shown one at a time: on the web the arrow, space and
page keys step through them, an animated block on a slide stepping through its frames before
the deck moves on (and a slide entered backwards showing its last frame); the terminal shows the
slides in sequence. Fuel's presentations are decks. An interface hinted `hints.web.Stage` is
shown as a stage: its primary panels alone, filling the window, with no masthead, menu or
panel around them; a deck on a stage is a 16:9 canvas, as large as the window allows, sized in
`em` against the canvas so that it scales with the screen, and `f` toggles full screen.

`Paragraph`, `Heading` (with an optional `id`, an anchor a local destination's fragment
targets; a `Row` may have one too), `Listing` (items may carry an `Action` or a destination),
`Quotation`, `Rule`, `Code`
(lines of tokens, `Note` marks — a segment, across lines if need be, or a zero-width *caret* at a
position, each with a style and a caption of phrasing — and `start`, the source line number of
the first line, which numbers the lines), `Diagnostic` (a tone, a `Location`, a message, an
excerpt, detail and a bolt code: what a compiler, a linter or a TEL reader reports), `Table` (columns with escritoire-style
`Sizing`; rows may carry a `Tone` and an `Action`, which is how master/detail is built),
`Record` (key/value facts), `Notice`, `Disclosure`, `Image`, `Video` (a silent one, played once when it comes into view), `Tree` (whose nodes may be collapsible, `open`), `Graph(vertices, edges)`,
`Chart` (sparkline, bars, histogram only), `Gauge(status, caption)`, `Trace` (an exception's
stack trace and its causes, as the model's own frames: `Block.Trace.of` converts digression's
`StackTrace`), `Group`, `Output`.

### Interface

An `Interface` is a title, a list of `Panel`s, global `Control`s, declared `Shortcut`s,
`Hints`, and a `Live` list of `Activity`s: the work in flight (a test run, a build, a session),
each a title, a `Status`, a toned state phrase and, when it has a view of its own, a
`Destination`. A `Panel` has a `Role` (Primary, Navigation, Detail, Inspector, Log, Prompt), a
`Priority` (Essential, Important, Peripheral: what gives way first), an optional `Relation`
(`DetailOf(panel)`, `Grouped(group)`), `Live` content, its own controls and hints. Nothing says
where a panel goes.

`Control`s are `Button`, `Field` (line, multiline or code, with a `Live[Decoration]` of
highlighting tokens and completions supplied by the application), `Choice` and `Toggle`. Each
names a handle (`Action`, `Input`, `Choice`, `Toggle`) the application created, a value with a
process-unique id.

An interface whose pages are read under a **purview** says so with `Interface.purview`: the
reader's wildcard imports and bookmarks, each the path of a local destination (a package's page
*is* the package) with a label. An application writes every qualified name in full; the renderers
elide what is imported (`Purview.elide`: the last imported segment of a chained run, and all
before it, go), so one rendered page serves every reader. `Inline.Import(path, label)` and
`Inline.Bookmark(path, label)` are the toggles, which the frontend answers itself: the web keeps
the reader's purview in a cookie (`pyro-purview`, read when a page is asked for, so the first
paint is right), shows it in the recto column, and on a toggle re-renders the panels under the
new purview; the terminal renders under the purview it is given and shows the toggles as nothing.

A reader has a language too. An `Interface` whose matter exists in several says which
(`languages`, written as `fr` or `fr-CA`, the one it is written in first) and which it shows
(`language`); the web then offers the choice in the menu bar, by each language's two letters,
keeps it in a cookie for every tool of the origin (`pyro-language`), and asks for the page
again. A page is opened for an `Audience`: the languages its reader would have, in order — the
cookie's, then the `language` of the user's configuration, then the browser's
`Accept-Language` — from which an application picks the one it has (`Audience.language`;
`WebFrontend.attend`, `WebService.attending`). Pyrocosm's own words (`Phrases`) are a
`Polyglot` each, in the ten languages of Soundness's documentation — English, French, German,
Spanish, Italian, Portuguese (Brazil's), Polish, Russian, Chinese (simplified) and Japanese; the
five of them cosmopolite lacks are `Tongue`'s own — and are said in the nearest of those to the
language shown: a regional variant reads as its language, and a language it has no words for
as English. What an application shows is the application's to translate. A tool whose own
words are in the same languages types each as a `Tongue.Phrase` (a `Polyglot[Text,
Tongue.Chrome]`, written `en(t"Runs") | fr(t"Exécutions") | …`) and reads it under the locale
its session was opened for (`given Locale[Tongue.Chrome] = audience.locale()`, then
`Phrases.runs()`), or `Tongue.english` where there is no reader to ask; it declares no
languages, and chooses no locale, of its own. `Timing.ago(instant, locale)` says how long ago
something was in the same reader's language.

`Hints` is an open, typed bag. Three vocabularies live in the model so an application can attach
any of them without touching a renderer: `pyrocosm.hints.*` (medium-neutral: `Proportion`,
`Minimum`, `Beside`, `Below`, `Compact`, `Follow`), `hints.terminal.*` (`Occupancy`, `Border`,
`MaxRows`) and `hints.web.*` (`Span`, `Card`, `Sticky`, `Side`, `Icon`, `Collapsed`). The rule
for adding a hint: a renderer *may* honour it; an application must never depend on it.

### Liveness and events

`Live[T]` is a reactive cell modelled on ultimatum's `Reading`: assignment from any thread wakes
every frontend showing it. It carries the same localised `unsafeAssumePure` seam that `Reading`
and `Panes` use, for the same reasons. Something rebuilt on a timer is given to its cell with
`settle`, which assigns only what is not there already, and says whether it did: a dashboard
which is quiet wakes nobody, and keeps no copy of what it last showed to compare with.

A cell whose content is many things holds a `Sequence` of them — a panel's `content`, a field's
`history`, an interface's `activities` — and not a `List`: a transcript grows by a block for each
thing said, and `append` (or `prepend`) adds one without copying the rest, as counting them or
finding one by its position does not walk them. The content nested within a block (a group's
members, a table's rows) is made whole and stays a `List`; what is asked of both — `Actions.of`,
a renderer's `blocks` — takes either.

`Event` is what a user did, in the vocabulary both media can honour: `Pressed(action)`,
`Edited(input, text, caret)`, `Submitted(input, text)`, `Chosen`, `Toggled`, `Key(keypress)`,
`Resized`, `Closed`. An application is one `handle(event)` function that mutates `Live` cells,
run under a `Frontend`:

```scala
trait Frontend:
  def run(interface: Interface)(handle: Event => Unit): Unit
```

### `Presentable`

```scala
trait Presentable extends Typeclass.Pure, Formal:
  type Form <: Inline | Block
  def exhibit(value: Self): Form
```

`value.exhibit` sits beside `show`, `inspect`, `teletype` and `render`. The verb is `exhibit`
because `present` is `Optional#present`. Resolution follows `Inspectable`: own instance, then
`Showable` as text, then a wisteria-derived structural rendering (product → `Record`, sum by
variant), then `toString`. Instances for Soundness types live in the companion: `Text`, numbers,
`Keypress`, `Quantity`, `Message`, `Error`, `StackTrace` and `Throwable` (both as a
`Block.Trace`), `List[T]`, `Markdown of Layout`.

## Renderers

### Terminal (`src/terminal`, on Ultimatum)

`Block → List[Teletype]` at a width (tessellate for wrapping, escritoire for tables, dendrology
for trees and graphs, ultimatum gauges, the theme's code colours for tokens, Ergo text for
maths).
The **arrangement solver** chooses from a small family of pane arrangements by role, priority,
`Minimum` hints and the current columns and rows: `Navigation` to a verso menu strip, `Primary`
to the main pane, `Detail`/`Inspector` to a recto strip when width allows (otherwise below,
otherwise behind a key), `Log`/`Prompt` to the bottom, and the interface's activities to a
band of captioned gauges beneath them, which has no rows while there are none. `Peripheral`
panels are dropped first as space shrinks, then `Important`; `Essential` always shows. Panels
become `Pane.Widget`s whose `Fixture` re-renders their `Live` blocks; `Form.run` supplies the
event loop, Tab focus ring, throttled repaint, and inline/fullscreen occupancy.

**Without a terminal.** A session needs a terminal for its output, to draw on, and for its
input, to read keys from. `Medium.detect` says whether a command has both (`Screen`) or not
(`Stream`: its output is a file or a pipe, or its input is), from what the launcher reports of
the client's streams, and the choice follows from it alone — no flag asks for one or the other.
`Frontends.console` is the frontend an application runs: a `TerminalFrontend` on a screen, and
on a stream a `PlainFrontend`, which prints the interface's main panel (its `Primary`, else its
`Transcript`) once, as plain text, when the interface is at rest. The title, the controls, the
other panels, the hints and the activities — the gauges of work in progress — belong to a
screen and are not printed, nor is a block which still animates. A run's board
(`Boards.show`) is not shown on a stream at all: it is gone from a screen once the run is
over, and the report the tool prints after it is the whole of the output. `Medium.stdio` gives
the streams to print that report through, with no escape sequences where the output is not a
terminal. A terminal which cannot be made into a screen costs the board and not the work:
`show` recovers from the failure itself, so no tool wraps it in a fallback of its own.

**A report.** What a command prints when its work is done is a list of blocks, and
`Reports.print` is the one way to print it, in a `Manner`. `Rich` is every block as the
renderer draws it. `Terse` is one plain line for each diagnostic, as a compiler writes one
(`src/Foo.scala:12:5: error: ↯/f.21.1 what is wrong`), without its excerpt or its detail, and
every other block as its characters alone. `Annotated` is terse, with a GitHub Actions
annotation (`::error file=…,line=…,col=…,title=…::…`) before each diagnostic's line.
`Manner.detect` chooses: annotated where the invocation's environment has
`GITHUB_ACTIONS=true`; else terse where `--terse` was given, an agent ran the command
(`Invoker`) or the output is not a terminal; else rich. Each diagnostic is printed on standard
error and every other block on standard output, an annotation among them. `Boards.board` and
`Boards.reporter` take the manner too, so that a terse run has no board and prints each problem
as a line when it is found.

### Web (`src/web`, on Honeycomb, Cataclysm, Graffiti, Perihelion)

`Block → Html of Flow` with semantic HTML and a checked stylesheet; web-native enrichment
follows from semantics alone (sortable tables, hover precision on amounts, disclosure, toasts
for live notices). The **arrangement solver** maps roles onto graffiti's page features:
`title` + the activities, as linked cards, → `Masthead`; `Navigation` → `VersoPanel`;
`Detail`/`Inspector` → `FoldableRectoPanel`; `Primary` → `Mainstay`, or `Dashboard` cards when there are several;
controls → a sticky toolbar; `Log` → a following card; `Prompt` → a docked bar. What the
terminal *drops* at narrow widths the web *collapses*.

One stylesheet, with the palette as CSS custom properties: `WebTheme.Ember` (the default: a
light, warm page with flame accents) or `WebTheme.SolarizedDark`, the terminal's colours. The
type is Propensity for titles, served from propensive.dev, and Roboto, a tenth narrower than
its normal width, for text and Roboto Mono for code and labels, from Google Fonts, with system
fallbacks; a Japanese page (`:lang(ja)`) has Noto Serif JP for titles and Noto Sans JP, at its
whole width, for text instead. Text is one size but for small tracked labels and code. The
spacing, radii,
measures and shadows are custom properties too (`--pyro-space-*`, `--pyro-measure`), so every
rule names a step of the scale. The masthead and its toolbar of global controls span the page;
the matter is centred within a measure, wider when a side column is present; a side column is
drawn only when a panel is arranged there; and every column stacks on a narrow viewport. One
WebSocket per tab carrying JSON patches (`Replace`, `Append`, `Enable`,
`Decorate`, `Focus`, `Notify`) down and (`Press`, `Edit`, `Submit`, `Choose`, `Toggle`, `Key`,
`Resize`) up, coalesced per animation frame. One generic script, `res/web/pyrocosm.js`, with
nothing app-specific in it.

Code has a module of its own beneath the web module, `pyrocosm-code`, on honeycomb and
cataclysm alone: `CodeRenderer` (a block of code as HTML, plain or animated, which
`HtmlRenderer` is one of), `CodeStyles` (its rules, every colour, face and length of which is
a custom property the page declares) and `CodeScript` (`res/code/pyrocosm-code.js`: the
animation, the timeline and a block's tabs, with no socket). A page which is not a Pyrocosm
application's — a website's own — depends on it and on the model, serves the script and the
rules itself, and draws code exactly as every tool does; the web frontend serves the same
script at the head of its own, as one `/pyrocosm.js`.

## The biggest challenges

1. **One description, two arrangement solvers.** The vocabulary must be rich enough for a Fume
   run to read as a dashboard on the web and a board in the terminal, yet small enough that
   applications do not smuggle layout in through hints. Expect revision after Fume and Flame;
   keep the solvers as rule tables. The gallery at several widths in both media is the judge.
2. **Two focus and input models.** Terminal: one focused widget, every key is ours. Browser:
   native focus, Tab and Ctrl-chords belong to the browser. Shortcuts are declared so the web
   intercepts only those; actionable rows give both media a native selection idiom.
3. **The code editor** (Flame): per-keystroke events, server-side decorations, completions,
   incomplete-line detection, in both `LineEditor` and contenteditable.
4. **Patch granularity.** `Live` cells are the unit of update; start coarse and coalesce.
5. **Capture checking.** `Live` needs the `Reading` seam; WebSocket handlers need the sealing
   already worked out in `flame_web.scala`; separation checking stays off in `web` for now.
6. **Graphs and charts on the web** in SVG, reusing dendrology's lane layout for topology.
7. **Highlighting is JVM-only**, hence tokens in the model.
8. **Sessions**: per-connection (Flame) and shared (Fume) interfaces from one `WebFrontend`.
9. **Degradation** to plain text and Markdown; keep `Block → Text` from day one.
10. **Verification** with yossarian `Pty` snapshots and tarantula screenshots of the gallery.

Found while building the model (M1):

- Two files whose names differ only in case (`pyrocosm.Hints.scala`, `pyrocosm.hints.scala`)
  collide on macOS; package-level files are named `pyrocosm_hints.scala`, as Soundness does.
- The fork compiler's `wildApprox` assertion fires on unannotated lambda parameters in
  murmuration `map`/`bind` calls; annotate them, as flame does.
- `Quantity[? <: Measure]` as a field type loses its bound; the `Amount` case is type-parameterised
  instead.
- A field named `notify` collides with `Object#notify`.

## Metadata in git notes (`src/notes`)

Every tool attaches metadata to source states through git notes, with one library,
`pyrocosm-notes`, so that no tool names a git command. A **Pyrocosm hash** (`Fingerprint`) is
the hash of a git tree: a commit's tree with a `Filter`'s exclusions removed (`read-tree` into a
throwaway index, `update-index --force-remove`, `write-tree`). Several commits share one
fingerprint (rebases, doc-only changes, squash merges) and a commit has as many fingerprints as
filters have been applied to it, so the relationship is many-to-many, and a fingerprint never
records which filter produced it: either a note exists for it or it does not.

| Ref | On | Body |
|---|---|---|
| `refs/notes/pyrocosm/commits` | a commit | the index: one fingerprint per line, oldest first, no duplicates |
| `refs/notes/pyrocosm/<kind>` (`bench`, `coverage`, …) | a filtered tree | the TEL document of a `Recordable` kind |

"The bench data for this commit" is `commit.record[Bench]`: the commit's fingerprints, newest
first, tried against the `bench` ref, the first with a note winning. "Record this run's bench
data" is `commit.record[Bench](filter, data)`: the fingerprint is computed, the note written on
the tree, and the fingerprint appended to the commit's index note if absent. `Notes` is the
capability for one repository (`fingerprint`, `fingerprints`, `bind`, `read`, `write`,
`commits`, `history`, `fetch`, `publish`); a `Recordable` names a kind and carries its TEL
codecs (`Recordable[Bench](t"bench")`).

Rules:

- The filter comes only from Pyrocosm-managed configuration, a tool's own
  `.pyrocosm/<tool>/config.tel` (a `notes` block of `exclude` and `include` globs), never from
  `.gitignore` or `.dockerignore`. Globs: `*` within a segment, `**` across segments, a bare
  name at any depth, a trailing `/` for a directory and its contents; an `include` overrides an
  `exclude`.
- A note on a tree does not need the tree to exist locally: git resolves a full hash without
  looking it up, so a clone that fetched the notes reads them without computing anything.
- The index is the only commit-keyed note and is append-only. Notes refs travel only by
  `fetch` and `publish` (`refs/notes/pyrocosm/*`); a push git rejects is reported as diverged,
  for `git notes merge` by hand until a merge strategy is chosen.
- `refs/notes/ci-attestation` (Soundness's signed in-toto envelope, keyed by its own
  `.dockerignore`-filtered tree) is a separate scheme and stays that way for as long as CI needs
  it; a fume-produced attestation will be a kind of its own under this layout, with no bridge.
- The opaque types (`Commit`, `Fingerprint`) live in objects (`Commits`, `Fingerprints`) and
  are exported from a file that imports nothing: an opaque type at package level can leak, and
  an alias resolved through a wildcard import in a file with an export of it is a cyclic
  reference (hence the root-qualified `_root_.anticipation.Text`).
- Proscenium's `List` is not Scala's: varargs reach it through `List(...)` literals or a
  fully-qualified `scala.collection.immutable.List`, a chained `::` resolves to the underlying
  list, and `has`, `reverse` and `filter` replace `contains`, `:+` and friends.


## The command line (`src/cli`)

Every Pyrocosm tool is an Ethereal daemon with an Exoskeleton command line, and each used to
hand-roll the same housekeeping differently. `pyrocosm-cli` gives them one `Tool`: a value
holding the command's name, the prose that opens its manpage, and the web front-end it can
serve, if any. The tool's own subcommands, flags and tab-completions are defined exactly as
before; `Tool.standard` wraps the dispatch and handles the standard subcommands first, falling
through to the tool's `arguments match` otherwise:

- `<name> help` prints how the tool is used: its subcommands and their options, and the exit
  statuses it can end with. `<name> help <subcommand…>` prints the same of one subcommand, and
  so does `--help` or `-h` straight after its words (`<name> hub ping --help`), or first on
  the line for the tool itself. It is the tree the manpage is written from, as a terminal shows
  it (exoskeleton's `Help.teletype`), so the two cannot disagree.
- `<name> about` prints the name and version, the executable, the daemon's pid and uptime,
  each service the daemon is running with the port it is reached on, and
  the configuration files consulted, the user's own and the three every tool shares, each
  marked absent when it is; `<name> --version` (or `-v`) prints the version alone.
- `<name> install` installs the shell tab-completions and the manpage (`--force` overwrites an
  installed manpage). The manpage is generated from the same help tree the completions
  register, so it lists the standard subcommands too.
- `<name> serve [--port N]` starts the web front-end in the daemon, in the background, and
  returns at once with its address; `<name> serve stop` stops it, leaving the daemon running.
- `<name> quit` stops any web front-end the daemon serves, then the daemon itself.
- `<name> hub` shows the machine's hub and the Pyrocosm tools running, here and on other
  machines. What is under it is the machine's, and the same whichever tool is asked:
  `invite`, `join`, `listen`, `connect`, `disconnect`, `ping`, `identity`, `peers` and `revoke`
  join machines together (below); `stop` stops the hub, `restart` replaces it with one from
  this tool's build, and `log` shows what it has logged (`--follow` goes on showing it).
- `<name> log [--follow] [--log-level]` shows what this tool's daemon's node has been doing.
  It is the tool's own, so it is not under `hub`, as `serve`, `quit`, `about`, `install` and
  `upgrade` are not: each of those is about this tool's daemon or executable.

Matching a `Subcommand` also suggests it, so the standard subcommands are tab-completed
alongside the tool's own. `--version` is read only when the first argument is a flag, so it is
offered for `<name> -<TAB>` without being attached to every subcommand. The first words which
are every tool's are `Tool.reserved`, made from the same list (`Tool.ui.standard`) `Tool#usage`
prints, for a tool which lets its users name things a command line may begin with.

What a command line means, and where a command prints, is the same in every tool:

- **Help is not an error.** `help`, `--help` and `-h` print on standard output and end with
  status `0`. A `--help` is the tool's only first on the line or straight after the words of a
  subcommand: after an operand it is the operand's, so `fever script.scala --help` gives the
  flag to the script.
- **A mistake is a usage error.** An unknown subcommand, an option the command does not take,
  and an operand which is missing or one too many each end with `Tool.UsageError` (`2`), said
  on standard error in one form, `<name>: ↯/f.14.1 usage: <synopsis>`, by `Tool#misuse`; an
  option which is not taken is named before the synopsis. Nothing is silently dropped: a
  command gives the options it takes to `arguments.strays`, and misuses what that finds.
- **Nothing fails silently.** A failure which escapes a command, a bug in the tool or a daemon
  out of memory, reaches the tool's backstop, `Tool#backstop`, which every tool gives its `cli`
  block: it is said on standard error as `<name>: ↯/f.14.11 the command failed unexpectedly:
  <what>`, the code carrying that of the error which escaped where it has one, with the first
  frames of where it was thrown, and the command ends with `Tool.Crashed` (`18`). A daemon
  whose heap is exhausted says how a larger one is set (`<NAME>_JAVA_OPTIONS`) and stops, so
  that the next command starts another.
- **Standard output is for results.** What a command was asked for goes to standard output;
  diagnostics, progress, usage errors and failures go to standard error, each failure after
  the tool's name and its code (`Tool#complain`), so that a pipeline reads only results.
- **A tool keeps its bare action.** What a tool does with no arguments is its own: Flame opens
  a REPL, Flare checks, Fume runs the tests, and the others print their usage. A flag first on
  the line belongs to that action, so `fume -c x.jar` is `fume run -c x.jar`; only `--version`,
  `--help` and their short forms are every tool's there.

Configuration comes from two TEL files, and `Tool` locates, parses and stat-caches both across
daemon invocations, so an edit is honoured by the next command: the repository's
`.pyrocosm/<name>/config.tel`, found by walking up from the invocation's working directory as
`.git` is found; and the user's `$XDG_CONFIG_HOME/<name>/config.tel`
(`~/.config/<name>/config.tel`). Both feed the `Configurator` cascade a `Setting` reads — flag,
then `<name>.*` property, `<NAME>_*` variable, repository file, user file — under the rules fume
established: a setting's camelCase name is a kebab-case keyword, a bare keyword reads as
`true`, a repeated keyword's atoms join with `:`, and a keyword with children is a block (a
`machine`, a `credential`) and no setting's value, even a setting of the same name. Two
keywords `Tool` reads itself, for a tool with a web front-end: `port`, and a bare `serve`, which
launches the front-end when the daemon starts (that is, on the first real invocation, under the
daemon's own monitor, so it outlives the client that happened to start it) and keeps it until
`quit`. Two settings are the user's rather than a tool's, and are read last of all from
`$XDG_CONFIG_HOME/pyrocosm/config.tel`, which every tool shares: `language`, the language the
user reads in; and `editor-link`, the URL a place in a file is linked by (`Editor`), which a
diagnostic's line number in a terminal is a link to. It is a template with `{path}`, `{line}`
and `{column}` in it: `file://{path}#{line}:{column}` unless the file says otherwise, and
`zed://file{path}:{line}:{column}` or `vscode://file{path}:{line}:{column}` for an editor with
a scheme of its own.

What a tool makes of its settings follows rules which are Pyrocosm's, so that one answer holds
in every tool:

- **A relative path is relative to where it was written**, and to nowhere else. There are
  three places, and one function which resolves a path against any of them
  (`Filing.resolve`, which reads `.` and `..` as a person writes them):
  1. A path written in a file is from that file's own directory (`Filing.beside`): a
     stylesheet a presentation names, a source a document quotes, a module's sources in a
     build file. It is so whether or not the file is in a project.
  2. A configuration is the one exception. A value from a file beneath `.pyrocosm/`, or from
     the user's own, resolves against the root of the project the command runs in, so that a
     configuration means the same from every directory beneath the root, and does not speak
     of the hidden directory it is kept in.
  3. A value from a flag, an operand, a system property or an environment variable resolves
     against the invocation's working directory, as anything else typed there does. The
     invocation brings that directory with it, and the path is resolved as the command
     arrives: what is kept afterwards is absolute.

  Nothing is resolved against the directory the process was started in. A daemon's is wherever
  the first command which needed it happened to be run, and means nothing to the commands
  which come after. The cascade gives a
  value and not its source, so `Tool#sourced(setting)` gives both (`Tool.Sourced`, with a
  `Tool.Origin` of `Invocation`, `Project` or `User`), by asking the invocation's sources
  apart from the files'; and `Project.resolve` takes what it gives. `Tool#path(setting,
  project)` is the two together.
- **A list has one source.** A list-valued setting is the list of the first source to say
  anything of it: a flag replaces the configured list, the project's file replaces the
  user's, and nothing is merged. The invocation writes the entries separated by `:`, and a
  file a field for each, so that only a file's entry can have a `:` in it. `Tool#list(setting)`
  reads one so, with where it was written, and `Tool#paths(setting, project)` resolves it.
  Each of `list`, `paths` and `path` takes, as `sourced` does, the source of the values to
  offer when the setting is completed (`values`, none unless given), since the one reading is
  what registers the setting.
- **A tool's directories are `Tool`'s.** `cacheDirectory` (`$XDG_CACHE_HOME/<name>`) for what
  can be made again, `stateDirectory` (`$XDG_STATE_HOME/<name>`) for what cannot, and
  `runtimeDirectory` for sockets and locks, with `cachePath`, `statePath` and `runtimePath`
  for a path beneath each; and, for a project, `projectCache(root)` and `projectState(root)`,
  each a directory under the tool's named by the digest of the project's root. No tool
  builds an `Xdg` path of its own, reads the user's home, or keeps what changes in the
  repository.
- **A service declares its settings.** A `Tool.Service` lists the `Setting`s it reads as
  `declared`, and `standard` registers them where a flag of the tool itself can stand, so
  each has a flag, is completed, and is in the manpage; `Tool#reader(service)` is what the
  service reads them through, a declared one from its flag first. A setting it does not
  declare is still read from the cascade by its name.
- **A port is a number, or the tool says so.** `Tool.port(name, default, description)` makes a
  port's setting and `Tool#port` reads it: what is written must be a whole number from 0 to
  65535 (`Ports.parse`), and anything else is reported with `↯/f.14.12` (`Tool#misported`),
  as a command line not understood if the invocation wrote it and as a configuration which is
  not valid if a file did. A daemon's service whose port is so written is not started, and
  every invocation says so until it is put right; no port is taken which nobody chose.
- **The fixed ports are one table**, `Ports`, where each is defined once:

  | Port | `Ports` | What listens there |
  |---|---|---|
  | `4319` | `flameRepl` | Flame's REPL |
  | `8061` | `fuelPresent` | `fuel present` |
  | `8090` | `hub` | the machine's web origin, served by the hub |
  | `8091` | `fumeListener` | Fume's listener for other machines' runs |
  | `8093` | `gateway` | the machine's gateway onto the swarm |
  | `8094` | `furyWork` | Fury's listener for other machines' work |

  A listener for other machines' work is started only where a configuration asks for it.

A command ends with an exit status which means the same in every tool. Pyrocosm owns `1`, `2`,
`3` and `8`–`31`, each a `Status` object in `Tool`, so that the manpage's EXIT STATUS section
lists whichever a command can end with; a tool's own are `32`–`99`, numbered from `32` in the
order it declares them; and `130` is what a shell reports for a command which was interrupted.
`4`–`7` are nobody's.

| Status | Name | When |
|---|---|---|
| `0` | `Exit.Ok` | the command did what was asked |
| `1` | `Tool.Failed` | the work found failures: tests failed, violations were found, a build did not succeed |
| `2` | `Tool.UsageError` | the command line was not understood |
| `3` | `Tool.Missing` | there was nothing to work on: no project, no configuration, no such file |
| `8` | `Tool.InstallFailed` | the tab-completions or manpage could not be installed |
| `9` | `Tool.NoUpgrade` | no newer release is available |
| `10` | `Tool.UpgradeFailed` | the newer release could not be downloaded or staged |
| `11` | `Tool.NoMachine` | no machine of that name is configured |
| `12` | `Tool.RemoteFailed` | the connection to another machine could not be made |
| `13` | `Tool.NoWeb` | the tool has no web front-end to serve |
| `14` | `Tool.NotServing` | the web front-end was not being served |
| `15` | `Tool.Unimplemented` | the feature is not implemented yet |
| `16` | `Tool.NoCredential` | no credential of that name is configured |
| `17` | `Tool.Misconfigured` | the configuration is not valid |
| `18` | `Tool.Crashed` | the command failed unexpectedly |
| `19`–`31` | | Pyrocosm's, for statuses to come |
| `32`–`99` | | the tool's own |
| `130` | `Tool.Aborted` | the command was interrupted |

A tool does not declare a status for a condition which has one above, and its suite asserts
that `Harness.statuses`, given every `Status` object the tool declares, finds nothing wrong:
that each is within `32`–`99` and no two share a number.

The version is not a constant in the code, where it drifts, but a `META-INF/pyrocosm/<name>/
version` resource the tool's build writes: the version a release or snapshot is published as,
when `<NAME>_RELEASE_VERSION` names it (the release and snapshot scripts both set it), else the
pinned version with the filtered tree hash of HEAD — the identity `make snapshot` would give
that commit — and `-dirty` if the working tree has uncommitted changes.

## The swarm (`src/bus`, `src/swarm`, `src/hub`)

Every tool's daemon is a NODE of one swarm, so that each tool knows what the others are doing
— a build in flight in Fury appears as a card in fume's masthead, linking to Fury's page —
with no configuration on one machine, and one invitation between machines. The swarm began as
Fury's: links kept honest by a heartbeat, invitations advertised over mDNS, a protocol versioned
by BinTEL acceptances. It moved here, generalised, once it was clear that every tool needed it.

**On one machine**, every tool's node is a LEAF of the machine's one HUB: the `pyrocosm`
process, which the first tool's daemon to find none starts from its own classpath
(`pyrocosm.ensure`, a `java -cp` of the daemon's own jars, so that nothing need be installed), and
which ends half a minute after its last leaf has gone. The hub takes a lock beside the registry
(`$XDG_RUNTIME_DIR/pyrocosm/swarm/hub.lock`), so two daemons starting one at once leave one, and
registers itself in `hub.tel` (its pid, start, the port of its loopback listener, the machine's
certificate fingerprint, the gateway port when it holds one, and the tool which started it),
written whole and moved into place. A leaf reads the record, links to the hub over loopback (TLS
to the machine's own certificate, the machine's own token), and links again, after a pause which
grows with each failure, whenever the link ends — starting a hub again if the record names none.
Everything a leaf knows of other nodes it knows through that link, so it forgets them all when
the link goes; and a hub passes on what a new link's snapshot teaches it, since its leaves and
the machines linked to it learn of nodes beyond that link only through the hub. The hub's
version is Pyrocosm's own, that of the Pyrocosm the tool which started it was built against,
which Pyrocosm's build writes into the hub's jar as a tool's build writes the tool's
(`META-INF/pyrocosm/pyrocosm/version`); which tool that was, and its version, is in the hub's
record, and `<tool> about` shows both. Neither decides anything: the acceptances each end sends
when a link is made are what let two builds talk. What it does is logged to `hub.log` beside the
registry, since no invocation reaches its journal; `<tool> hub log` shows it.

`<tool> hub stop` asks the hub to end, as an interrupt does, and leaves a mark beside the
record (`hub.rest`): while it is there, a leaf which finds no hub starts none, so the hub stays
stopped though daemons are running. The next invocation of any tool removes the mark and starts
a hub, as a first invocation does. `<tool> hub restart` stops the hub and starts one from that
tool's build, which is how a hub of an older Pyrocosm is replaced without quitting every tool.
While there is no hub, no front-end is reached at the machine's origin; a daemon which cannot
reach a hub serves its own on a port of its own (below).

**Between machines**, the hub is the machine's GATEWAY: on the machine's swarm port — 8093 by
default; `swarm`, `swarm-port` and `swarm-token` in any tool's config, or `<tool> hub listen`
— it accepts other machines, and relays what it hears on one side to the other. A leaf cannot
listen, advertise or keep a link to another machine itself, so it asks the hub, in a `request`
(`listen`, `unlisten`, `invite`, `connect`, `disconnect`, `status`) the hub answers with a
`reply`; what a tool does with the files the machine shares — issuing an invitation, joining by
one, revoking a machine — it does itself. A link to another machine is the machine's, not the
tool's: a tool quitting does not drop it, and `<tool> hub disconnect` does. Another machine
joins by an invitation (`<tool> hub invite`, one word, good for one machine until it expires,
during which the hub advertises the machine on the local network so the joiner finds it by name)
or by a `machine` declaration and `connect`. An invitation is issued for the tool `pyrocosm`,
and the token it grants admits its bearer to every tool's listener — fume's worker among them —
so joining a machine's swarm is joining it for all of them. A joiner's hub links to the inviter's
hub; the inviter's relays between its joiners, as the hub of its spokes. An event's hops are
bounded at four: a leaf's to its hub, that hub's to another machine's, and that hub's to its
leaf, with one to spare. Nothing in the API names the topology, so it can become a mesh later.

**The bus.** Every link carries BinTEL documents under `Wire`'s schema, each written to the
acceptance the other end sent when the link was made (BinTEL §8.4), so two builds whose
protocols differ still say what both can read: a field added later is `Optional`, which either
reads; a message added later is a form of its own, which the newer build must downgrade from.
Each node advertises itself as it joins and every half-minute after (`Advertised`: its node,
services and ports, capabilities, load, whether it is the gateway), says when it leaves
(`Left`), publishes each change of its activities (`Updated`, coalesced to one per activity per
quarter-second; `Ended` at once) and may publish events of its own (`Tool`, a BinTEL payload of
at most 16 KiB, at most fifty a second). Every event carries its origin and the origin's
sequence, by which a node acts on it once however many links bring it, and a hop count which
bounds how far a gateway relays it. The API is `Swarm.start`/`of`, `nodes`, `activities`,
`expose`, `publish` and `subscribe(Filter)`; `<tool> log` shows the journal.

Two limits of stratiform's resolver shaped the wire: a record holding a sum does not resolve,
so each kind of event is a `Wire` message of its own rather than an envelope holding an event;
and a scalar field named like a record definition does not either. An activity travels as its
TEL text, under the model's own codecs for `Inline` and `Status`, which evolve with the model.

**In the front-ends.** `Presence` (in the model) is the seam: a frontend attaches the
interfaces it shows, so every activity of the process goes out on the bus, and shows what came
in without knowing how. The web masthead carries a second row of cards for other nodes'
activities, each labelled with its tool and machine and linking to the view which shows it
there — an internal destination travels as `/open?activity=<id>`, which the originating
front-end answers by pressing the activity's own action and sending the browser to its page —
and the menu bar lists the tools running, as they come and go. The terminal publishes too, and
shows only its own activities: it is one run's view, not a dashboard.

**Jobs.** Work which nobody is watching is the daemon's all the same: a run whose output is
piped, or which an agent launched over MCP, a build in the background, a run for another
machine. Each daemon has a registry of its jobs (`Jobs.shared`, which is its presence's): a
`Job` has an id, a title, a status and a phrase about how it is going, as an activity has, a
destination, when it started, who asked for it (`invoker`), and, once it has ended, how
(`Job.Outcome`: `succeeded`, `failed`, `cancelled`, `timed-out`) and when. A tool begins a job
with what calls it off, says how far it has got, and finishes it; the registry keeps those
running and the last fifty which have ended. The running jobs are among the presence's
activities with no interface attached, so they go out on the bus, and every other tool, on
this machine and on those linked to it, shows them; a board or a dashboard shows them by
mirroring the registry into its interface (`Jobs#mirror`), and a job an attached interface
shows already, by the same id, is published once, as the interface shows it. The tool's MCP
server lists them (`jobs`), in one shape for every tool.

**Pages.** The web front-end serves a page at *any* path a browser navigates to (one the
fallback declines, and whose `Accept` asks for HTML), telling the session where it is with
`Event.Located(path)` *before* rendering, so the first paint is the right content and a
`#fragment` finds its anchor; a click on a local link, and the browser's back and forward,
send the same event over the socket while the script keeps the address bar current
(`pushState`, keeping the query which names the session). The application answers a `Located`
as it answers a press — by setting its cells — and decides what a path it does not know shows.
In `run` mode every tab shares the one session, so a `Located` moves them all, as a press
does, and the address of each follows; a tool whose pages are per tab (fuel) uses `serve`.

Following a link within the page is an economy over loading the page at its address, and
never another route: the address is the truth, and the browser's history is made of addresses
the server serves whole. So the script keeps what it shows to the address by one rule — the
session is told whenever the address comes to name another page, and must answer (a `located`
patch, after the panels' own, carrying the number of the asking) — and leaves to the browser
whatever it cannot see through to that answer: a link is followed as any link while the socket
is closed, an asking is made again when the socket reopens, and an address whose page is not
confirmed within ten seconds is loaded afresh. Each history entry's scroll position is kept in
the entry's state (`scrollRestoration` is `manual`, since the browser would restore it to a
page whose content had yet to change) and gone to when its page is confirmed; a place on the
page already shown is the browser's own fragment navigation. A `Local` destination travels over
the swarm as an external URL, as an internal one does.

**The servers are this machine's own.** Every HTTP server here is bound to the machine's
loopback address, and answers a request only as this machine names itself (`Locality`): a
request whose `Host` is not `localhost`, a name beneath it or a loopback address is refused,
and so is one whose `Origin` is a page from anywhere else. A request which says neither is
answered, as a client which is no browser sends. The hub asks this of every request, whichever
tool it is for, and a front-end or an MCP server which has a port of its own asks it too. It
is what MCP's streamable HTTP transport requires of a server, and the servers carry out what
they are asked, so it is asked of all of them.

**One origin, and one server.** The hub serves the machine's one web origin, on 8090 (or a
port of its own while that is taken, which it advertises either way): every tool's front-end
under it at `/<tool>/`, a page at `/` naming the tools, and the stylesheet. It is also the
machine's one HTTP server: a tool's daemon serves nothing itself. Its front-end, on port 0 (the
default), is a MOUNT of the daemon (`Mount`, held by name in the process's `Presence`: `serve`
for the front-end, `mcp` for its MCP server), and binds no port. The daemon keeps a PASSAGE to
the hub, a link of its own beside the swarm's, to the port the hub's advert names as its
`passage` service, and says over it what it has mounted (`Passages.attend`, which `Tool` starts
with the node). For each request for a tool's path the hub asks the daemon, in a message of the
passage's own (`Passage`: a method, a target, headers, then the body as raw bytes), and writes
the daemon's answer (a status, headers, the body) to the browser; a browser's socket is opened
at the mount, admitted or refused, and its messages passed each way as text until either end
shuts it. Only a mount which says it has sockets is asked (`Mount.Socketed`: a front-end, for
its pages' tabs); one asked of any other, as of an MCP server, is refused. None of it is HTTP: only the hub reads and writes that. Nothing is rendered at the
hub either: the tool's front-end knows its prefix (`Presence.prefix`, which the tool's command
line sets to `/<tool>`; `WebFrontend(prefix = …)` otherwise) and names every path under it —
`HtmlRenderer.href`, the script, the stylesheet, the wordmark, `/open` — while accepting a
request with or without it. The script treats only a same-origin path under the prefix as this
application's own, and sends `locate` with the prefix stripped, so the application, its
fallback and its purview see their own paths; the purview cookie is kept for the prefix's paths
alone. A leaf advertises its front-end (as a `serve` service on port 0, while it is a mount)
with its path under the hub's origin as its URL, so an activity card anywhere links there.

Everything sent down a passage is written by one thread at each end, from a queue: a thread
interrupted while it writes to a socket closes the socket, and a tab's pump is interrupted when
its tab goes, which must not take every other tab and request with it. Each socket's messages
are heard at the tool on a thread of that socket's own, in order, so that what one tab sets
going delays neither the link nor another tab.

A front-end given a port (`--port`, or `port` in a configuration) is served there, by a server
of its own, as it always was, and so is one a command shows and takes away
(`WebFrontend.transient`). And two builds may differ: a hub of an earlier build names no
`passage`, or refuses the link, so the daemon tells its presence (`Presence#direct`), and
whatever is mounted takes a free port as well, which its node advertises and that hub finds it
by; a tool of an earlier build has no passage, so the hub passes a request for its path to the
port its node advertises, as it is, and tunnels a browser's socket to it (`Portal.forward`,
`Portal.tunnel`).

**One MCP endpoint.** `/mcp` on the origin is every tool's at once (`Aggregator`): a client
initialises one session there; `tools/list`, `prompts/list`, `resources/list` and
`resources/templates/list` are each tool's answers merged, a tool's tools and prompts named
under its prefix (`fume_run`); `tools/call` and `prompts/get` are routed by that prefix to the
tool's own `/mcp`, under a session the hub opens there as it is first needed, and the tool's
answer passed back; a resource is read from the tool its URI's scheme names (`fume://schema`),
and otherwise from whichever tool answers for it; `DELETE` ends every session. The hub knows
only which tool is which: a tool's tools are its own, and nothing of synesthesia is in the hub.

A tool serves its MCP server by `McpService` (the `mcp` module, which alone depends on
synesthesia): a service of its daemon which every daemon of the tool runs from its start. On
port 0 it binds none: it is the daemon's `mcp` mount, which the hub asks over the daemon's
passage, as it asks the front-end; a tool which gives its server a port has it served there,
and its node advertises that as `mcp`. So a tool's tools are at the origin for as long as its
daemon lives, whether or not its front-end is served. The hub finds a tool's server by its
`mcp` mount, then its front-end's mount, then its `mcp` port, then its front-end's port, on
which an older tool mounts its server, and on which a tool still mounts it (`McpService.answer`,
as the front-end's fallback) for an older hub, since the hub is whichever tool's daemon started
it. A tool's own `/<tool>/mcp` is still proxied like any path.

A tool's server is made from `McpServer`, which has what every tool's had of its own: the
session, the version (a development build's, which is no semver, serves as `0.0.0`), the
documentation from the tool's jar, and four tools every daemon answers alike: `daemon` (the
tool, its version, its pid, the machine, and each service it is running with its port, from
`Tool.services`), `jobs` and `job` (the registry's, each as `McpServer.Job`) and `cancel`. A
specification is derived from the methods a server's own object declares, with the annotations
of those they override, so a tool takes each of the four by overriding it in a line, and
declares its resources itself, since a resource's URI is the tool's own. A service is given
the settings it declares (`McpService(server, port, always, declared)`), so a tool's
`mcp-port` is a setting with a flag, as its other ports are.

The tools are asked for their listings at once, and one which has not answered within five
seconds lists nothing; a call waits for its tool. A request the tools would answer is refused
without a session the hub opened — 400 if it names none, 404 if it names one the hub does not
know, as after the hub has started again, which tells the client to initialise again.

Not carried: the server-to-client stream a GET opens, so a tool cannot yet send progress, log
or ask the client anything through the hub, and a tool whose call would take long answers at
once and is asked again (fume's `launch` and `run`). Nor does the hub say when the tools
change (`listChanged` is false): a client which listed before a tool's daemon started lists
again to see it. Both wait on the stream. Not yet: two daemons of one tool on one machine, of
which the first is the one asked.

## Roadmap

- **M0 Scaffold** (done): `build.mill` on the flame pattern, modules `model`, `terminal`,
  `web`, `demo`, `test` (and later `notes`); Makefile; shared CI workflow.
- **M1 Model** (done): the types above; `Presentable` with its fallback chain, product and sum
  derivation, and table derivation for lists of case classes; instances for Soundness types;
  TEL codecs for `Inline` and `Block` with a full-model round-trip test; the `compiler` module
  for harlequin and delicious. Not yet: stenography (types in diagnostics) and a schema
  fingerprint for version skew, as `probably.Streamer` does.
- **M2 Terminal renderer** (done, first cut): `TerminalRenderer` renders every block to styled
  lines at a width (tessellate, escritoire, dendrology, ultimatum gauges) with a plain-text
  path; `TerminalArrangement.plan` is the rule table from roles, priorities and `Minimum`
  hints to verso, centre, recto, log, prompt and status bands, and `build` makes the pane
  tree; `TerminalFrontend` conducts it on Ultimatum's `Form`, binding every `Live` cell to the
  form's redraw wake. Fixtures: `PanelFixture` (live content, selectable actions, scrolling),
  `ButtonFocus`, `ToggleFocus`, `ChoiceFocus` and `CodeField` (decorations, ghost text,
  completions, history, Enter-versus-newline). Two Ultimatum limits shaped it: `bindWake` is
  private to ultimatum, so the frontend binds cells itself; and Tab is the form's own focus
  key, so Right accepts a completion. The gallery's `static` mode prints the overview without
  a session. Not yet: inline links as focusables, mouse, and the `Resized` event.

  Found while chasing a lag that grew the longer the gallery ran: a fullscreen `Form` repaints
  only the entry that handled a key and any entry with a `period`, and it re-arms its
  animation timer after every refresh but clears its "timer pending" flag on *every* `Redraw`
  event, including an application's. So a redraw request while the timer is pending arms a
  second timer, each timer re-arms itself forever, and a `Live` cell assigned seven times a
  second (the gallery's gauge) leaks seven permanent timers a second: within twenty seconds
  the form was refreshing a thousand times a second, every refresh re-rendering every panel
  twice (once to measure, once to paint), and keystrokes queued behind it. The upstream fix
  is for the timer's wake to be distinguishable from an application's (`Terminal.Info.Tick`,
  say), or for `Form` to clear the flag only for its own wake. Pyrocosm's side, which stands
  on its own: `Refreshable` fixtures report a period only while *marked* (a cell of theirs was
  assigned) or while their content genuinely animates (`pulse`); the frontend binds each cell
  to a wake that marks its fixture and queues a `Redraw` only when no refresh is already
  coming (no timer armed, and nothing else marked); and `PanelFixture` caches its rendering
  by content identity, width, focus, selection and animation frame, so a refresh costs a
  render only for what changed. With this the gallery refreshes ten times a second at a few
  per cent of a core, however long it runs.
- **M3 Web renderer** (done, first cut): `HtmlRenderer` renders every node to semantic HTML
  carrying `pyro-*` classes and handle ids; `WebArrangement.plan` maps roles to page features
  and `PyrocosmPage` is the graffiti page (masthead with title, activity cards and a connection
  pill; global controls as the top menu; navigation verso; detail recto; primary, log and
  prompt as cards); `WebStyles` is the one stylesheet and `WebTheme` the palette; `WebFrontend`
  serves the page and script, binds every `Live` cell to a patch broadcast over one WebSocket
  per tab, and validates every incoming id against the interface's handles; `pyrocosm.js` is
  the generic script. Patches so far: `replace`, `value`, `enable`/`disable`, `check`/`uncheck`,
  `select`, `class`/`unclass`. `gallery serve [port]` runs the gallery on it, from the same
  `Session` as the terminal. The markup is meant to be restyled by serving another sheet, so
  it keeps to these rules: every class names what an element *is* (`pyro-gauge`,
  `pyro-series-value`) or a state it is in (`pyro-empty`, `pyro-selected`, `pyro-online`,
  `pyro-incomplete`), never how it looks; nothing carries a `style` attribute; and the
  stylesheet is linked, not embedded. Graffiti's `html` inlines a `<style>`, so `PyrocosmPage`
  composes its own `markup` from the same `frame` and `head` seams with a `<link>` to
  `/pyrocosm.css`, which `WebFrontend` serves from `css`. A bar chart is a `figure` holding a
  `dl` (a series is a `dt`, each value a `dd` with a `meter`), a gauge a `figure` with its
  `figcaption`, a duration a `time` with a `PT…S` datetime, a field's history a `data-history`
  attribute, and an incomplete field a `pyro-incomplete` class on the field itself (its
  decoration is replaced by innerHTML, so the state travels by its own `class`/`unclass`
  patch). A field's tokens still ride in a hidden `span`: honeycomb registers `template` as a
  void tag, and the serializer decides voidness from the registry by name, so a container
  defined here serializes empty; once honeycomb's `Template` is a container the span can
  become one. `Block.Heading(1)` inside a panel still emits `<h1>`, as the content asks.
  Found while building it:
  - Cataclysm's `css"…"` checks a substitution against the property's MDN grammar and only
    accepts a hole as a *whole* value, so `border: 1px solid $colour` is rejected, and a lone
    colour is never valid for `background` (its grammar has a mandatory comma; use
    `background-color`). Hence the palette is emitted as the design said: `WebTheme.variables`
    is a `:root` block of `--pyro-*` custom properties, read from text at runtime (the parser
    accepts any value for a `--` property, and no interpolator knows custom properties), and
    every rule refers to `var(--pyro-…)` as literal text, which always validates. Per-case
    rules (tones, accents) are read from text the same way.
  - `urticose.Service` is stopped with `cancel()`; `Channel#send` `logs Websocket.Event`, so
    the frontend imports `silentLogging`; honeycomb boolean attributes take `= true`.
  - Reading CSS needs a `Diagnostics` given (`fulminate.errorDiagnostics`) as well as a
    `Tactic[Css.Errors]`; showing it needs a `cataclysm.formatting` given.
  Not yet: graphs as SVG (a graph is a dependency list), sortable tables, `Focus` and
  `Notify` patches, the `Resized` event, and clean shutdown on Ctrl+C under the Ethereal
  launcher. (Per-page sessions and the editor came with M6's groundwork.)
- **M4 Gallery**: every node, every role and priority, a ticking gauge, a selectable table
  driving a detail panel, a code field with fake decorations; `demo terminal` and
  `demo serve` (both exist, driven by one `Session`); rendered at 40/80/160 columns and
  phone/laptop/wide viewports. Permanent visual regression fixture. Still to do: the width and
  viewport renderings, and tarantula screenshots.
- **M5 Fume** (started): fume's `Blocks` converts its `Doc` (statuses, data, tables,
  sparklines, histograms, pending lists, groups) and its live table of checks to blocks, and
  `Board` is an `Interface` of a following primary panel and a progress gauge, rebuilt from
  `Model.state()` at most ten times a second and shown by `TerminalFrontend` in place of the
  hand-rolled `Live` board (its own `ScreenRoot`, byte-level key parser, resize probe and
  ticker are gone). Leaving the board aborts the run; the run finishing stops the board through
  `Frontend.stop`, added for this. Found while doing it: profanity's `interactive` closes the
  console's stdin at the end of a session, which under an Ethereal daemon is the client's
  socket, so anything printed afterwards (fume's report) was lost; the terminal frontend now
  gives the session a detachable stdin whose close only unblocks the key pump. `fume serve`
  serves a `Dashboard` interface (the journal's runs as navigation, the chosen run's blocks
  as the primary panel, its progress as status) on `WebFrontend`; a run started while it
  serves registers its `Board`, so the page tails the very cells the terminal shows, which
  is principle 5 made real. Not yet: the static report still goes through fume's `Render`
  (the terse mode and the GitHub annotations it waited for are here now, as `Reports`);
  palette and figures moving here; detail and log panels; per-tab selection on the dashboard.
- **M6 Flame** (done): Flame's user interface is one `ReplInterface` in flame.core, an
  `Interface` (a transcript, a code prompt, and on the web a navigation panel of sessions) and
  an event handler, driven by an `Engine`: the socket to the server process in the terminal
  (`SocketEngine`), the in-process `Sessions.Connection` on the web (`LocalEngine`). Every
  submission appends a pending entry ending in a `Gauge(Indeterminate)`, which streamed output
  grows with `Block.Output` chunks and the reply replaces in place, so an async fill and a
  synchronous answer are the same path; the entry is made as the request is, once its id is
  known, since an in-process engine answers before `request` returns. The server, under
  `Repl.Rendering.Exhibit`, sends results as blocks: the value through Pyrocosm's
  `Presentable` cascade inside the compiled wrapper (`ExhibitRender`), diagnostics as notices
  with highlighted types and code, captured output by stream, stack traces through the model's
  own `StackTrace` exhibit; carried on the wire as the TEL text of a product wrapping the
  blocks, since BinTEL cannot yet derive a codec for `List[Block]` and a TEL document is a
  record, not a sum. The hand-written terminal client (its live-highlighting replay, completion
  and scope tables, transcript replay) and the web's bespoke JSON protocol, script, page and
  `HtmlRender` are gone; `--basic` and the REST API are kept, on `Inspect`. Exercised by
  `gallery repl`, `gallery serve repl`, Flame's suite (a fake engine drives the interface; an
  exhibiting session's replies are checked as blocks) and pseudo-terminal and raw WebSocket
  sessions against a running server.
  - Added here for it: `Decoration.marks` (error spans underlined in the field),
    `Block.Output` (captured output behind a stream gutter, wrapped hard), an
    application-owned `Field.history`, transcript clearing (a transcript shrinking below what
    is committed clears the screen and scrollback at the next cycle), `WebFrontend`'s
    `fallback` for an application's own routes, `TerminalFrontend` taking the inline anchoring,
    growth and shrink policies, the products-only structural fallback of `Presentable`, a Tab
    with no candidates reaching the application as `Event.Key(Tab)`, a keep-alive ping and a
    reload after refused handshakes in the script, atomic `Live.amend`, and
    `Token.Accent.Command`.
  - Found: a wake from any cell but the transcript's reported no entries, which read as a
    cleared transcript once anything was committed, so every keystroke after the first commit
    reset the screen (the blank rows it left looked like a separator arriving one commit late);
    a bordered panel hid its content but not its border during a commit, leaving an empty box
    in the scrollback (the border is now built of edges that hide with the content, and its
    bands take no share of the stack's height); a `Group`'s members are rendered tightly, with
    no blank line between a submission and its result; a completion row longer than the field
    wrapped and pushed the value row out (rows are cut to the width); stratiform wrote an empty
    atom's preceding space, which its own parser refused as a trailing space, so a document
    holding an empty token, cell or phrase could never be read back, and a compiler message
    with a blank line inside it made Flame drop the whole reply's blocks. Fixed in the
    Soundness tree (pending a release), and sidestepped here: the model's `Text` encoder
    writes an empty text as a compound with no atom, which reads back as the empty string.
  - A resize reflows the committed scrollback unpredictably, so an inline session replays:
    once the size has settled (a drag fires many events), the cycle ends, the screen and
    scrollback are cleared, and the settled entries are committed again at the new width in
    one frame painted once, then the rest and the prompt resume. The form never sees a
    resize: each event clears the screen and resets the block at once, so a drag shows a blank
    screen rather than frames painted against a geometry that no longer holds (which read as a
    slow response, since the picture did not change until the replay). Code lines and a field's
    value wrap hard at the width, with the caret following, so nothing is clipped at a narrow
    width. An async run's streamed chunks show while it is pending; its reply carries the
    whole output itself, so the chunks are not kept beside it.
  - Knowingly left: the code-versus-prose border colour (the verdict shows as a detail note);
    a Flame theme (the default palettes are used); `/tasty` and `/bytecode` as tables (they
    arrive as output text).
- **M6b Git notes** (done): the `notes` module above, with a suite driving a scratch
  repository through fingerprints, index binding, the reverse index, history, and a publish and
  fetch through a bare remote. Fume's roadmap items 3.1 and 3.2 build on it.
- **M6c Stack traces** (done): `Block.Trace`, an exception chain as the model's own frames,
  replacing the notice-and-table exhibit. The terminal lays it out as digression's own
  rendering does (accents by package, bold last segment, repeated names and plumbing subdued,
  `↳` rows for inlining, `caused by:`), at the panel's width, with the file, colon and line as
  one word aligned on the colon; the web is a section and a frame table with `pyro-trace-*`
  classes and `--pyro-trace-*` theme variables, its source column folding on a narrow viewport.
  `Throwable` exhibits through it.
- **M6d Diagnostics** (done): one way to report an error at a place, for Flare's findings,
  Fever's and Fuel's compile errors, Fury's and every tool's TEL errors, and later Fume's
  failing test bodies. `Block.Diagnostic` (tone, `Location`, message, excerpt, detail);
  `Block.Code.start` numbers an excerpt from its line in the file; a `Note` may span lines, is
  a caret when it has no width, and carries phrasing as its caption. The terminal draws the
  margin, underlines a segment in the note's tone and sets `╱╲` beneath a caret, with the
  caption after the mark, wrapped to the room that remains; a diagnostic is headed by a ribbon in
  three shades of its tone — a glyph, its line as a link to the place, its code — beside the
  first line of its message, with the rest behind a bar in the tone, and its file named once
  above every diagnostic about it. The web does the same in a `pre`
  (`pyro-lineno`, `pyro-marker`, unselectable numbers) and frames a diagnostic as an article.
  `Block.Code.excerpt` cuts the lines around notes from a whole file; `Block.Note.of` reads a
  denominative `Span` in any of its modes. The compiler module turns an `anthology.Notice` into
  a diagnostic (`Notices.diagnostic`, with Flame's delicious conversion — types, code samples,
  frontier's search trees — moved here; stenography stays a hook) and keeps a harlequin
  fragment's offset, focus and diagnostics. `Block.Diagnostic.of` does the same for a
  `Tel.Error` with its span (a parse error's own, or its `Tel.Focus`'s), highlighted by
  `TelSyntax`, a lexical TEL tokeniser written here for want of one in stratiform, and a
  candidate for Soundness. Not here: Fuel's offset of a fenced block's lines into its Markdown,
  which needs punctuation to say where a fence begins.
- **M6e Animation** (done): a code block as a sequence of slides, animated in the browser,
  through an intermediate form between what an author writes and what a renderer shows.
  `Block.Code.path` names the file a block is the content of, shown in a header strip above
  it; `Block.Code.alternatives` are the block's labelled versions (`Alternative(label,
  language, lines, notes, animation)`), of which the block's own lines are the first's, shown
  as tabs in that strip on the web (the script switches them) and as the first in the
  terminal. `Block.Code.animation` is an `Animation(atoms, slides, placements, transitions)`: an `Atom`
  is a token with an identity that holds across slides; a `Placement` puts an atom on a line
  of a slide; a `Slide` is one complete state of the block — its lines (named by an identity
  that holds across slides), its annotations (`Note`s, which add to the tokens or change how
  they are shown without changing them), its `label` (phrasing), its `language` (its own; the
  block's otherwise) and its timing (`hold`, the seconds a played animation rests on it; `at`,
  its time on the page's one clock); and a `Transition` is what happens between two slides —
  its `kind` (`Morph`: surviving tokens move and the rest fade; `Fade`: the slide goes before
  the next appears; `Edit`: the change typed with a cursor, representable now and rendered
  later, as a morph until then), its `duration`, and what departs, arrives, moves between
  lines, and which lines are removed and inserted. `lines` stays the first slide, so a
  renderer that cannot animate — the terminal, a static page — shows a correct block.
  `Animation.of(frames, details)` aligns the slides as one diff — each slide is its tokens in
  sequence with a break token between lines, dissonance's `evolve` runs over those sequences
  with no notion of similarity, so a token survives exactly when the diff keeps it (surviving
  tokens never reorder), and a line is named by the break that ends it, so a line remains,
  however it grew or moved, exactly when its end survives — and derives the transition into
  each slide from the alignment, so that it never disagrees with the slides and what a step
  does is known, and testable, before it is rendered. A `Slide.Detail` says what is known of
  a slide before alignment (label, hold, at, language, notes, and the kind and duration of
  the transition into it); `of` adds the index and the line names. The web renderer emits
  slide 0 with `data-atom` on each token, its annotations on whole atoms (an atom is never
  split) with marker rows beneath their lines as a plain block draws them, its language on
  the block, beneath it every slide as a step — its number circled beside its label, the
  first current — and the animation as JSON (labels and captions as
  rendered phrasing) in a hidden `pyro-animation-data` element. `pyrocosm.js` plays a
  transition — the server's between neighbours, or a morph it derives for a jump — in
  phases: the slide's annotations fade out; departures fade; a morph moves the
  survivors by FLIP — it measures every atom's place, rebuilds the target slide's lines (with
  its marker rows, unseen) from the same nodes keyed by atom, and animates each from where it
  was, so an inserted line, a reflowed line and a move across lines all follow from geometry
  measured rather than predicted — while a fade only lets the block reach its new height;
  arrivals fade in; and the target's annotations fade in, in its language. A `Focus` note
  fades everything in the block but what it marks (the atoms' opacity transition, so a frame
  focuses and unfocuses as its marks come and go). The step of the
  slide moved to is marked current as the move begins; a click on another step jumps to its
  slide, and one made mid-move is gone to once the move settles, the latest click winning.
  Arrow keys when focused, space plays, `prefers-reduced-motion` jumps. The page has one clock: a
  block any slide of which has an `at` is timed (a slide without one follows its predecessor
  by that slide's `hold`, 1.5 s unless said), the script makes a bar at the foot of the page
  — play, the clock, a scrubber — when a timed block is wired, space outside any block
  toggles it, and at each tick every timed block shows the last slide due, scrolled into
  view; stepping a block by hand pauses the clock. Not yet: the edit transition played, and
  the terminal stepping slides.
- **M6f The terminal's page** (done, first cut): `TerminalRenderer(justify = true)` spreads
  each wrapped row of a paragraph to the width but a paragraph's last and any short by more
  than a third, as Fuel's `fuel show` wants a page set; off by default, since a log or a
  board reads better ragged. An animated block, which a terminal cannot step, is its slides
  in sequence, each under `step n of m` and its label, with its own notes.
- **M6g Purview** (done): `Purview` (imports and bookmarks, each a local path and a label),
  `Interface.purview`, `Inline.Import` and `Inline.Bookmark`, renderer-side elision of imported
  prefixes (`Purview.elide`, shared by both renderers), the recto card of the reader's imports
  and bookmarks, and the `pyro-purview` cookie, read when a page is asked for and set by a
  `cookie` patch after a toggle, which the frontend answers itself with every panel re-rendered.
  Written for Fuel's API pages, which write every name in full and give the project's own
  imports as the starting purview. Not yet: an `Event` telling the application the purview
  changed, and the terminal stepping into a purview of its own.
- **M7 Fury and Fluence**: Fury's `FrontEnd` as an interface with the target DAG as a graph;
  Fluence pages as blocks with the API tree as navigation.
- **M8 Hardening**: Markdown renderer, themes, ARIA from roles, optional Scala.js client,
  finer `Live` granularity if profiling requires, hint vocabulary revised from real use.

## Releasing

Pyrocosm releases to GitHub Releases, as the rest of the ecosystem does since Soundness #1929:
a release is cut by tagging, and the tag is the only place the version is declared. Wait for CI
to go green on the commit, and then `git tag -s X.Y.Z && git push --tags`. The tag fires
`.github/workflows/release.yml`, which runs the shared `release.sh` in propensive/.github: it
gates (a signed tag, a green CI run on that very commit, every pin a released version), builds
from a cold tree, stages the library jars with their POM and ivy.xml embedded under
`META-INF/maven/`, uploads them into a draft, checks every asset's digest against the local
file, and only then publishes. A consumer installs a release into its local ivy repository with Soundness's
sync script pointed here (`SOUNDNESS_RELEASE_REPO=propensive/pyrocosm python3 sync_releases.py
X.Y.Z`; the shared CI workflow does this from an `extra_releases` input), and names this
repository among Burdock's hints when repackaging a launcher (`--github propensive/pyrocosm`),
so the jars on its classpath are matched to the release's assets by digest and externalized.

`make sync-releases` wraps that script here and in each consumer, defaulting to the version
`build.mill` pins: in a consumer it installs the released jars a local build then resolves,
instead of whatever a Pyrocosm checkout's `publishLocal` last left in `~/.ivy2/local`; here it
installs the published bytes, which is how a release is verified once it is out. `make
sync-staged` installs the jars of a local `make stage` under the same version, so a release
candidate can be tried in Fume or Flame before anything is tagged. Both overwrite what
`publishLocal` installed, and `publishLocal` puts it back.

## Decisions

- Arrangement is renderer-owned; the model carries roles, priorities, relations and hints.
- The browser side is a thin generic script, not Scala.js, for now.
- Reactive cells plus an event stream, not Elm-style pure views.
- Fume before Flame: Fume's `Doc` is already the block model; Flame's editor is the hardest
  control.
- Pyrocosm is its own repository depending on published Soundness components; the typeclass and
  every instance live here.
- Every source file imports the ecosystem through the umbrella, `import soundness.*`, as Fume and
  Flame do, rather than naming each library. A name the umbrella also carries is excluded from it
  (`import soundness.{Token as _, *}`), since a wildcard import outranks a definition made in
  another file of the same package; what the umbrella leaves out (`murmuration.zip`,
  `perihelion.Channel`, `clavichord.Keypress`, whose re-export widens its cases) is imported by
  name, with the reason stated where it is not obvious.
- `Presentable` / `exhibit`; `portray` is the fallback verb.
- Help is asked for with `help`, `--help` or `-h`, is printed on standard output, and ends with
  status `0`; an unknown subcommand or option is a usage error, on standard error, with status
  `2`. Results go to standard output, and diagnostics, progress, usage errors and failures to
  standard error. A tool keeps what it does with no arguments, and a flag first on the line
  belongs to that.
- The streams, in full: standard output is for what a command was asked for — a table of
  results, a summary, a listing, a sentence which is the answer — so that it can be piped to
  another program whole; standard error is for everything said about the run — each diagnostic,
  progress, a usage error, a failure. A report's blocks are sent to one or the other by what
  they are (`Reports.print`), a `Block.Diagnostic` to standard error and any other block to
  standard output, so a tool which prints its report through `Tool#report` follows the rule
  without deciding anything. A problem printed as it is found (`Boards.reporter`) is on the
  stream it would be on in the report afterwards.
- The rule is for streams which can be told apart. Where standard output and standard error
  are both the terminal, everything a command prints on either goes down standard output
  (`Medium.joined`, which `Tool.stdio` and `ambient` apply): the two reach the client by
  routes of their own, so a report printed on both would be read out of order, or torn in the
  middle of a line, and the output stream is the one a board is drawn on, which the report
  must follow. Where either is redirected or piped, each block is on its own stream.
- No stream which is not a terminal is sent an escape sequence, whatever the other is: a
  command whose output is piped prints plainly on both, and one whose errors alone are
  redirected (`2> file`) has them written without the styling its output keeps
  (`Medium.bare`).
- How a report is printed is never a tool's choice, and has one flag: `--terse` (`-t`), which
  every tool spells so (`Tool.ui.Terse`). Without it a report is rich at a terminal, terse for
  an agent or where the output is not a terminal, and annotated in a GitHub Actions workflow.
- A command the user interrupts ends with status `130` (`Tool.Aborted`), whatever its work had
  found by then: `Attend.watch` traps the interrupt, and `Attend.aborting` runs the work under
  it and gives the status.
- A condition every tool has ends a command with one exit status, which is Pyrocosm's, in every
  tool: the work found failures (`1`), the command line was not understood (`2`), there was
  nothing to work on (`3`), the configuration is not valid (`17`), the command failed
  unexpectedly (`18`). What only one tool can report is that tool's own, in `32`–`99`.
- A tool's listener for other machines' work is opt-in, in every tool: it is started only where
  the configuration asks for it, by the service's keyword, or the command line does, by the
  tool's subcommand for it, and a daemon never starts one of its own accord. `PeerService`, by
  which every such listener is made, cannot be a service the daemon `always` runs. It admits
  the bearer of the secret its own token setting names, where the tool has one and it is
  written, and otherwise of the machine's token, as the machine's gateway does; and a caller
  the machine invited. What a tool may hand its work to is each machine whose daemon of that
  tool advertises the service on the swarm, and each machine declared in a `machine` block
  (`PeerService.offers`); the words of `capability` describe a machine both in its listener's
  handshake and in what its node advertises, so the two are described alike. Which of the
  machines offered is used, the user's choice or the tool's, is each tool's own.

## Shared services

Every tool does the same things the same way, because each is done once, in Pyrocosm, and a
tool calls it rather than writing its own. Two modules carry what the others do not:
`pyrocosm-system` (checked, beneath `remote`, `notes`, `swarm`, `hub` and `cli`) holds the JVM
services — `Filing` (a file replaced whole, a scratch directory, a canonical path, a `~/`
expanded), `Digests`
(Blake3, of bytes, parts, trees and classpaths), `ObjectStore` (content-addressed blobs),
`Frames` (length-prefixed records, split strictly from a list or lazily from a chain),
`Runtimes` (the process's classpath under Burdock), `Processes` (a detached process, and one
run to its end for its status and its output with its errors), `Platform` (the host's
operating system and processor, and the machine's facts: processors, heap, load, name and
process id, each asked of the JVM in that one place), `Digests.stamp` (a file's size and
modification time, by which a rebuilt jar is noticed), `Filing.nearest` (the walk up to a
project's marker), `Diversions` (per-thread `System.out`, which is Soundness's
`Stdio.divert`), `Memo` (a value
kept until its file changes, and `Memo.document`, every configuration file read so), `Shares`
(data one tool publishes for the others, below) and
`Timing` (durations) — and `pyrocosm-harness` the plain-`java`
runner of a tool's own suite. The `cli` module holds the rest: `ambient` (the execute wrapper
every dispatch arm uses, whose body has all that `execute`'s has: the invocation, the resident,
the erased `Effectful`, and streams a task may capture), `Tool.stdio` (the streams it prints
through), `Tool.usage` (generated
from the subcommands), `Tool#misuse`, `unimplemented` and `complain` (a mistake or a failure, in
one form, on standard error), `arguments.strays` (the options a command does not take),
`Tool.reserved`, `Tool.columns`, `Tool.project` (root, resolution, entries, atoms),
`Tool.cacheDirectory`/`stateDirectory`/`runtimeDirectory`/`projectCache`/`projectState`,
`Tool#sourced`, `list` and `port` (a setting with where it was written), `Resources`,
`Attend.until` (the wait for Ctrl+C), `Attend.watch` and `Attend.aborting` (work which Ctrl+C
ends with `Tool.Aborted`), `Tool#report` (a command's report, printed in the manner its
invocation calls for) and `Tool.terse` (whether `--terse` asked for a terse one), `WebService` (a web front-end the daemon serves: a session for every
tab, or with `shared` one interface for them all, each session ticked by a task of its own so
that a slow tick delays no other; `started` and `stopped` hooks, the second called once for each
serving, by `stop` or by the serving's own end; and `prepared`, for what a serving makes once
and its sessions share), `WebFrontend.transient` (the front-end of a page a command serves for
itself, a presentation say: it has a `Presence` of its own, so the hub's route to the tool's
front-end is left alone, and `bound()` says which port it took),
and the `decodables`/`interpretables` givens. The model has what every dashboard is made with:
`Live#settle`; `Actions.Keyed`, which keeps one action for each thing an application lists, by
whatever it knows the thing by, and names the thing again when its action is pressed; and the
`selected` flag of a `Block.Item` and a `Block.TreeNode`, for the one the rest of the interface
is showing, which each renderer marks in its one way (the accent, and strong; `pyro-chosen`
and `aria-current` on the web) so that no application styles it. `pyrocosm-charts`, a module of
its own so that only a tool which draws charts depends on tasseomancy, has `Charting`: the
theme's chart colours as a `ChartPalette`, each written into the drawing as the custom property
the theme sets it by (`--pyro-chart-fg`, `--pyro-chart-series-1`, …), so that a chart follows
the page into its dark mode; the page's label face for its lettering; and `Charting.Plot`, a
chart as a `Figure` which is sent only the parts of each new drawing which changed. The model
also has `Markdowns` (the one Markdown
conversion, with hooks), `Progress`, `Tels.headed` and the check of a TEL document against a
schema the tool ships (`Tels.schema` reads the schema from the tool's resources, `Tels.faults`
finds every fault rather than the first, and `Tels.diagnostics` says each at its line of the
file, a fault with no place of its own at its parent's); the terminal `standardRendering`,
`TerminalRenderer.print`, `Boards.reporter`, `Manner` and `Reports` (a report rich, terse or
annotated, each block on its stream), `Invoker`/`GithubActions`, and `Medium`,
`Frontends.console`, `Boards.board` and `Boards.showing` (a screen or a stream, and what is
shown on each); `PeerService` (a tool's listener for the same tool on other machines, made
from its codec and what it does with a caller; where the service is offered; and a connection
to it) with, in `pyrocosm-remote`, `Blobs.pack` and `Blobs.unpack` (files as one jar which is
the same bytes whenever it is made, and back, beneath one directory and nowhere else) and
`Blobs.supply` and `Blobs.gather` (blobs sent over a session in chunks, and received until
the supply ends); the compiler `Classpaths`,
`Notices.diagnostics`, `ScalacOptions` (the one list of the options every tool's compile passes
the fork, in its parts: `repairs`, `reporting`, `language`, and `houseOptions`, which is all of
them) and `CompilerSession` (a compiler held open on a thread of its own, for a REPL's lines
or a document's fragments: `compile`, `probe`, `alive`, `retire`); the notes a byte-bodied `Recordable` and the operations a census needs.

**Names.** Each tool keeps things of its own which a person must tell apart at a glance, and
which its front-ends list: Flame its sessions, fume and Flare their runs, Fury its builds. Each
is called an adjective and an animal, and Pyrocosm issues the name (`Names`, in
`pyrocosm-swarm`): no tool makes up its own, so no two things on one machine are called the
same, whichever tools they belong to, and "brave-otter" said to any tool, or to a person, means
one thing. `Names.shared.issue(tool)` gives a name which is the asking process's until it gives
it back (`release`) or ends; `claim(name, tool)` takes a name somebody chose, as a session of
Flame may be given, so that it is issued to nothing else; `held` is every name held on the
machine, with the tool and process holding each. The words are those of Nomenclature's lexicon,
400 adjectives and 250 animals, which make a hundred thousand names.

What is held is one small file, `names`, beside the hub's record, read and written under a lock
(`names.lock`) taken for the moment that takes. It is a file and not a question put to the hub
because a name is wanted at once, as a session or a run begins, and must be had whether or not
the machine has a hub then; and because the names of a daemon which has ended are freed by its
being gone, as the hub's record is, with nothing to tidy up. The two words are chosen apart, so
that names differ in both: each is one which the fewest names now held have, and of those, one
never issued, at random, or else the one issued longest ago. So all 250 animals are in use
before two names share one, and all 400 adjectives, and what a name meant a moment ago is not
soon meant again. A tool gives a name back when the thing no longer appears in its lists, not
when it finishes, so a finished run and a running build never share one. Names are the
machine's: two machines may each have a brave-otter, and what is shown of another machine's is
shown with the machine.

**Shares.** What one tool knows and another wants — Fuel's line about each entity of an API,
which Flame shows beside a completion — is exchanged as a file, not a conversation: the
publisher writes a RaTEL image (Soundness's random-access encoding of TEL) and every other
tool maps it into memory, so that finding one record by its key reads that record and nothing
else, from pages the processes share. `Shares.publish(path, value)` writes the image of a
value's type beside the file and moves it onto it, under the name's lock, and does nothing
when the value is what is already there; `Shares.Reader(path).read(…)` lends the mapped image,
asking the filesystem first — one `stat`, at most every 50ms — whether a newer file has been
published, and mapping that instead. So a reader is always current without being told of a
change, needs neither the swarm nor the publisher's daemon, and has the last publication from
its first moment. A share is `$XDG_CACHE_HOME/<tool>/<project digest>/share/<name>.ratel`
(`Shares.path`), in the cache the publishing tool keeps for its project, which a reader finds
from its own directory with `Shares.root`. The image carries its schema: a reader asks for
members by keyword and repeats none of the publisher's types, so a publisher may add members
freely; the member marked `@key` is the one `find` descends an index for. The bus remains for
what is small and momentary; a peer connection for what is asked of a running tool.

The conventions the tools share, decided 2026-11-02:

- **Exit statuses.** `1`, `2`, `3` and `8`–`31` are Pyrocosm's, the conditions every tool has
  among them (`Tool.Failed`, `UsageError`, `Missing`, `Misconfigured`, `Crashed`); a tool's own
  are `32`–`99`; `130` is a command the user interrupted (`Tool.Aborted`). The table is in "The
  command line", above, and `Harness.statuses` is the check a tool's suite makes of its own.
  (`1` and `3` became Pyrocosm's on 2026-12-28, when every tool's own moved into `32`–`99`.)
- **Error codes.** Every error and diagnostic is named by a bolt code, the scheme of all of
  Propensive's projects: `↯/f.<subdivision>.<error>[.<variant>]` for Pyrocosm's and its tools',
  where each module of Pyrocosm (`Bolts.harness` 1 to `Bolts.cli` 14), then of each tool, is a
  subdivision, in the order of their dependencies. `fulminate.Error#bolt` gives an error's code,
  and `Block.Diagnostic#code` a diagnostic's, which the renderers show after its severity
  (`error [↯/f.8.1.3]`); a TEL error's comes from Soundness. A compiler notice has none yet:
  Proscala gives each message a code under `-Zbolt-codes`, but anthology's `Compiler.Notice`
  does not carry it. A code carrying another names the error reported
  on account of it: a failed ping, `↯/f.10.1/f.8.1.3`. The record of what every code means is
  `bolt.tel`, at the root of this repository, which the index in propensive/bolt names.
- **Width.** `COLUMNS` in the invocation's environment, else the terminal's own report, else
  100; never more than 160. `Medium.columns` is the rule, and `Tool#columns` is it.
- **Plain output.** A command's output is plain, its characters alone with no escape sequences,
  unless its output stream is a terminal and `NO_COLOR` is unset, or set to nothing, in the
  invocation's environment (`Medium.styled`). No tool asks: `ambient` gives every command's body
  streams which already are one or the other, the standard subcommands print through the same
  (`Tool.stdio`), and a command with an `execute` of its own takes them from there; though no
  command needs one, as `ambient`'s body is given the invocation, the resident and the erased
  `Effectful` that `execute`'s is, and so may trap a signal or ask what is prospective. The error
  stream follows the output stream, because a `Stdio` has one termcap for both.
- **Durations.** One grammar, `<number>[ms|s|m|h|d]`, decimals allowed, a bare number being
  seconds; one rendering, the coarsest unit first down to seconds (`1h 0m 5s`), or `420ms`.
- **Content addressing.** Blake3, as lower-case hex, everywhere: a tool's caches, `Blobs`'
  store, a classpath's identity.
- **Notes.** Every tool's git notes live under `refs/notes/pyrocosm/<kind>`, so one refspec
  publishes them all; a kind's body is whatever bytes its `Recordable` says.
- **Rendering.** `import pyrocosm.standardRendering.given` is the one import of the table style,
  the text metric and the gauge palette; a gauge is in the terminal theme's colours, and a
  theme says what its ground is.

Each of `Filing.canonical`, `Digests.tree`, `ObjectStore`, `Frames.split`,
`Runtimes.classpath`, `Processes.detach`, `Diversions`, `Timing`, `Tool.atoms`,
`Classpaths.entry`/`path`, `decodables.boolean`, `interpretables.int`, `Repeated`, `arguments.operands` and `Harness`
is the one place a Soundness-shaped operation is awaited; each has an issue in
propensive/soundness, and goes when the operation lands.
