                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃    Pyrocosm, version 0.1.0.                                                                      ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://propensive.dev/pyrocosm/                                                          ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package pyrocosm

// Excluded from the umbrella: `Control` (coaxial), which would outrank this package's own
// definitions, since a wildcard import beats a package member declared in another file.
import soundness.{Control as _, *}

import attributives.textAttributive
import dysasymptotics.linearSize
import formatting.compactJsonFormatting
import htmlDoms.whatwg
import htmlDoms.whatwg.*
// `Span` is imported by name, so it means the HTML element and not the name the umbrella also
// offers: hiding it from the umbrella works too, but `-Wunused` thinks it unused.
import htmlDoms.whatwg.Span
import nomenclature.CssClass.nominative

// The web's arrangement: the same roles as the terminal's, mapped onto graffiti's page features
// rather than onto pane bands. Nothing is dropped: a peripheral panel is collapsed by the
// stylesheet on a narrow viewport instead.
object WebArrangement:
  case class Plan
    ( navigation: List[Panel],
      primary:    List[Panel],
      detail:     List[Panel],
      log:        List[Panel],
      prompt:     List[Panel] )

  def plan(interface: Interface): Plan =
    def role(role: Panel.Role): List[Panel] = interface.panels.filter(_.role == role)

    Plan
      ( navigation = role(Panel.Role.Navigation),
        primary = role(Panel.Role.Primary) + role(Panel.Role.Transcript),
        detail = role(Panel.Role.Detail) + role(Panel.Role.Inspector),
        log = role(Panel.Role.Log),
        prompt = role(Panel.Role.Prompt) )

// The page: a masthead holding the title, the activities as linked cards and the connection
// indicator, with the global controls beneath it as a toolbar; navigation on the verso side;
// detail on the recto side; and the primary, log and prompt panels as the main matter. A side
// whose panels are absent is not drawn, so a page without detail has no right-hand column. Each
// panel is a card whose content element the frontend replaces by id when its `Live` cell
// changes.
//
// The features are mixed in so that the chrome encloses the matter: `Mainstay` wraps the
// columns in `<main>`, `Masthead` puts its `<header>` before it, and `TopMenu`, last, puts the
// menu bar — the wordmark and a link to the configuration page — before that.
object PyrocosmPage:
  // `<meta name="pyro-session" content="…">`, naming the page's session for the script.
  val SessionMeta = Tag.void["meta", Whatwg](presets = proscenium.Map(t"name" -> t"pyro-session"))

  // `<meta name="pyro-prefix">`: the path this application is served under, when it is not the
  // origin's root, for the script to open its socket and tell its own pages from another's.
  val PrefixMeta = Tag.void["meta", Whatwg](presets = proscenium.Map(t"name" -> t"pyro-prefix"))

  // `<meta name="pyro-phrases">`: the script's own words in the reader's language, as JSON by
  // the names it knows them by, so that the script is one file whatever the language.
  val PhrasesMeta = Tag.void["meta", Whatwg](presets = proscenium.Map(t"name" -> t"pyro-phrases"))

  // A language on `lang`, as honeycomb declares the attribute but no way to attribute a value
  // to it.
  given language: Text is Attributive to Whatwg.Language = (key, value) => (key, value)

  // `data-history="…"` on a field: the application's history, seeded for the script.
  given history: ("data-history" is Attribute of Whatwg.Textual in Whatwg) =
    Whatwg.globalAttribute()

  // `data-version="…"` and `data-incomplete="…"` on a decoration's state: the version of the
  // text it describes, and whether that text is an incomplete prefix, for the script.
  given dataVersion: ("data-version" is Attribute of Whatwg.Textual in Whatwg) =
    Whatwg.globalAttribute()

  given dataIncomplete: ("data-incomplete" is Attribute of Whatwg.Textual in Whatwg) =
    Whatwg.globalAttribute()

  // A `crossorigin` value on a `link`, as honeycomb declares the attribute but no way to
  // attribute a value to it.
  given crossorigin: Crossorigin is Attributive to Whatwg.Crossorigin =
    (key, value) => (key, value.show)

  // The mode button's icons: a crescent moon for the dark mode, a sun with eight rays at the
  // compass points for the light, and a smaller sun behind a crescent for the mixed. All three
  // are drawn, and the sheet shows the one the document's `data-mode` names, so the right one
  // is there before the script runs. The markup is constant, so it is read unsafely.
  // The markup is built from pieces only to keep its lines short: the text is the same.
  private def icon(mode: Text, shapes: Text): Html of "svg" =
    val namespace: Text = t"http://www.w3.org/2000/svg"
    val names: Text = t"pyro-mode-icon pyro-mode-$mode"
    val frame: Text = t"""viewBox="0 0 24 24" aria-hidden="true" fill="none""""

    val strokes: Text =
      t"""stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round""""

    unsafely:
      t"""<svg xmlns="$namespace" class="$names" $frame $strokes>$shapes</svg>"""
      . read[Html of "svg"]

  private val moon: Text =
    t"""<path fill="currentColor" d="M21 12.8A9 9 0 1 1 11.2 3a7 7 0 0 0 9.8 9.8z"/>"""

  private val sun: Text =
    val disc: Text = t"""<circle cx="12" cy="12" r="4"/>"""
    val cardinal: Text = t"M12 2v3M12 19v3M2 12h3M19 12h3"

    val diagonal: Text =
      t"M4.93 4.93l2.12 2.12M16.95 16.95l2.12 2.12M4.93 19.07l2.12-2.12M16.95 7.05l2.12-2.12"

    t"""$disc<path d="$cardinal$diagonal"/>"""

  private val sunAndMoon: Text =
    val disc: Text = t"""<circle cx="8" cy="8" r="2.5"/>"""
    val cardinal: Text = t"M8 1.5v2M8 12.5v2M1.5 8h2M12.5 8h2"

    val diagonal: Text =
      t"M3.4 3.4l1.42 1.42M11.18 11.18l1.06 1.06M3.4 12.6l1.42-1.42M12.6 3.4l-1.42 1.42"

    val crescent: Text = t"M22.2 17.6A5.2 5.2 0 1 1 16.4 11.8a4 4 0 0 0 5.8 5.8z"
    val rays: Text = t"""<path d="$cardinal$diagonal"/>"""
    t"""$disc$rays<path fill="currentColor" stroke-width="1" d="$crescent"/>"""

  val modeIcons: List[Html of "svg"] =
    List(icon(t"dark", moon), icon(t"light", sun), icon(t"mixed", sunAndMoon))

// `prefix` is the path the application is served under (`/fume`, say), empty at the root: it goes
// before every root-absolute path the page names, so one application can be served beside
// others on one origin.
class PyrocosmPage
  ( interface: Interface, renderer: HtmlRenderer, theme: WebTheme, session: Optional[Text] = Unset,
    presence: Presence = Presence.shared, prefix: Text = t"", styled: Boolean = false,
    scripted: Boolean = false )
extends Archetype, Archetype.Viewport, VersoPanel, RectoPanel, Mainstay, Masthead, TopMenu:
  import HtmlRenderer.{cls, panelId, classes, ariaLabel}
  import HtmlRenderer.given
  // The attribute givens are imported wholesale: a macro summons them, which `-Wunused` does not
  // see, so it would call any of them imported by name unused.
  import PyrocosmPage.given

  private val plan: WebArrangement.Plan = WebArrangement.plan(interface)

  // The reader's locale, for Pyrocosm's own words, and the language of the page: the one the
  // interface shows its matter in, if it says, and otherwise that of those words.
  private given locale: Locale[Tongue.Chrome] = renderer.locale
  private val spoken: Text = interface.language.or(Tongue.code(locale))

  // The reader's choice of language, when the interface has its matter in more than one: each
  // by its two letters (in full, where two share them), the one shown chosen. The script keeps
  // a choice in a cookie and asks for the page again.
  private def languages: Html of Phrasing =
    if interface.languages.stdlib.size < 2 then Html.Fragment[Phrasing]() else
      val items = Tongue.labels(interface.languages).map: (code: Text, label: Text) =>
        if code.lower != spoken.lower then whatwg.Option(value = code, title = code)(label)
        else whatwg.Option(value = code, title = code, selected = true)(label)

      Select
        ( id = t"pyro-language",
          `class` = cls(t"pyro-language"),
          `aria-label` = Phrases.language(),
          title = Phrases.language() )
        (items*)

  override def pageTitle: Text = Inline.plain(interface.title)
  override def versoWidth: Quantity[Rems[1]] = 15.0*Rem
  override def rectoWidth: Quantity[Rems[1]] = 20.0*Rem

  // The recto holds the detail panels and, for an interface read under a purview, the reader's
  // imports and bookmarks.
  private val hasRecto: Boolean = !plan.detail.nil || interface.purview.present

  // A side column exists only when a panel is arranged there: the matter alone, otherwise.
  protected override def versoArrangement
    ( panel: Html of (? <: Flow), content: Html of (? <: Flow) )
  :   Html of (? <: Flow) =

    if plan.navigation.nil then content else super.versoArrangement(panel, content)

  protected override def rectoArrangement
    ( content: Html of (? <: Flow), panel: Html of (? <: Flow) )
  :   Html of (? <: Flow) =

    if hasRecto then super.rectoArrangement(content, panel) else content

  // The controls other than a field are phrasing, so they fit the top menu; a field is flow.
  def controlFlow(control: Control): Html of Flow = control match
    case field: Control.Field => fieldHtml(field)
    case other                => this.control(other)

  def control(control: Control): Html of Phrasing = control match
    case Control.Button(label, action, enabled) =>
      val style = cls(t"pyro-button")

      if enabled() then Button(id = action.id, `class` = style)(renderer.phrase(label))
      else Button(id = action.id, `class` = style, disabled = true)(renderer.phrase(label))

    case Control.Toggle(toggle, label, state) =>
      val style = cls(t"pyro-toggle")

      val box =
        if state() then Input.Checkbox(id = toggle.id, `class` = style, checked = true)
        else Input.Checkbox(id = toggle.id, `class` = style)

      Label(box, t" ", renderer.phrase(label))

    case Control.Choice(choice, options, current) =>
      val items = options.indexed.map: (option, index) =>
        val value: Text = index.n0.toString.tt

        if index.n0 == current() then whatwg.Option(value = value, selected = true)(Inline.plain(option))
        else whatwg.Option(value = value)(Inline.plain(option))

      Select(id = choice.id, `class` = cls(t"pyro-choice"))(items*)

    case _: Control.Field => Html.Fragment[Phrasing]()

  // A line or multiline field is a textarea. A code field is an editable `code` element, which
  // the script paints with the decoration's tokens: a textarea cannot carry styled spans. A
  // field whose text is an incomplete prefix says so in a state class, which a patch keeps
  // current; its history is seeded in a data attribute.
  def fieldHtml(field: Control.Field): Html of Flow =
    val group = cls(t"pyro-field-group")

    val decorated =
      Div(id = t"${field.input.id}-decoration", `class` = cls(t"pyro-decoration"))
        ( decoration(field) )

    val state: List[Name[CssClass]] =
      if field.decoration().incomplete then List(cls(t"pyro-incomplete")) else Nil

    field.kind match
      case Control.Field.Kind.Code(_) =>
        Div(`class` = List(group, cls(t"pyro-empty")))
          ( Code
              ( id = field.input.id,
                `class` = cls(t"pyro-field") :: cls(t"pyro-editor") :: state,
                contenteditable = t"true",
                spellcheck = t"false",
                `data-history` = field.history().in[Json].show )
              ( field.value() ),
            Span(`class` = cls(t"pyro-placeholder"))(field.placeholder.or(t"")),
            decorated )

      case kind =>
        val rows = if kind == Control.Field.Kind.Line then 1 else 3

        Div(`class` = group)
          ( Textarea
              ( id = field.input.id,
                `class` = cls(t"pyro-field") :: state,
                rows = rows,
                placeholder = field.placeholder.or(t"") )
              ( field.value() ),
            decorated )

  // What the script reads to decorate a field: its state (the version of the text it is for,
  // and whether that is incomplete), the highlighting tokens (hidden; the script paints an
  // editor with them, rebased through any edits since that version), the note, and the
  // completions, which the script also turns into suggestion text. The prompt is not read but
  // shown: it is laid over the start of the field's first row, which the script indents by
  // the prompt's width, so that the text starts past it.
  def decoration(field: Control.Field): Html of Flow =
    val decoration0 = field.decoration()

    val state: Html of Flow =
      Span
        ( `class` = cls(t"pyro-state"),
          hidden = t"",
          `data-version` = decoration0.version.toString.tt,
          `data-incomplete` = (if decoration0.incomplete then t"true" else t"false") )
        ()

    val prompt: Html of Flow =
      if decoration0.prompt.nil then Html.Fragment[Flow]()
      else Span(`class` = cls(t"pyro-prompt"))(renderer.phrase(decoration0.prompt))

    // The tokens as code lines, so the decoration's marks lay over them as a code block's notes.
    val tokens: Html of Flow =
      if decoration0.tokens.nil then Html.Fragment[Flow]()
      else
        val lines: List[Block.Line] = Block.Line.split(decoration0.tokens)
        val count: Int = lines.size

        val rendered: List[Html of Phrasing] =
          lines.indexed.map: (line: Block.Line, index: Ordinal) =>
            renderer.codeLine(line, decoration0.marks, index.n0 == count - 1, index.n0)

        Span(`class` = cls(t"pyro-tokens"), hidden = t"")(rendered*)

    val detail: Html of Flow =
      if decoration0.detail.nil then Html.Fragment[Flow]()
      else Div(`class` = cls(t"pyro-note"))(renderer.blocks(decoration0.detail))

    // A candidate that replaces the whole text says so, for the script; one with info has it
    // after its signature.
    val list: Html of Flow =
      if decoration0.completions.nil then Html.Fragment[Flow]()
      else
        val items = decoration0.completions.map: (completion: Control.Field.Completion) =>
          val classes: List[Name[CssClass]] =
            if completion.whole then List(cls(t"pyro-replacement")) else Nil

          val info: Html of Flow =
            completion.info.lay(Html.Fragment[Flow]()): info =>
              Span(`class` = cls(t"pyro-info"))(info)

          Li(`class` = classes)
            ( Code(completion.name),
              Span(`class` = cls(t"pyro-signature"))(completion.signature),
              info )

        Ul(`class` = cls(t"pyro-completions"))(items*)

    Html.Fragment(state, prompt, tokens, detail, list)

  def panelContent(panel: Panel): Html of Flow =
    val (content, serial) = panel.content.versioned
    val id: Text = t"${panelId(panel)}-content"

    Div(id = id, `class` = cls(t"pyro-panel-content"), `data-serial` = serial.show)
      ( renderer.blocks(content) )

  def card(panel: Panel): Html of Flow =
    val classes =
      List
        ( cls(t"pyro-panel"),
          cls(t"pyro-role-${panel.role.toString.tt.lower}"),
          cls(t"pyro-priority-${panel.priority.toString.tt.lower}") )

    val heading: Html of Flow =
      panel.title.lay(Html.Fragment[Flow]()): title => H2(renderer.phrase(title))

    // The controls follow the content, as a prompt's editor follows its transcript, unless the
    // panel asks for them first (`hints.web.Leading`), as a search field heads its results.
    val leading: Boolean = panel.hints.has[hints.web.Leading.type]

    val controls: Html of Flow =
      if panel.controls.nil then Html.Fragment[Flow]()
      else
        val style: List[Name[CssClass]] =
          if leading then List(cls(t"pyro-controls"), cls(t"pyro-leading"))
          else List(cls(t"pyro-controls"))

        Footer(`class` = style)(panel.controls.map(controlFlow)*)

    if leading
    then Section(id = panelId(panel), `class` = classes)(heading, controls, panelContent(panel))
    else Section(id = panelId(panel), `class` = classes)(heading, panelContent(panel), controls)

  private def cards(panels: List[Panel]): Html of Flow = Html.Fragment(panels.map(card)*)

  // The menu bar: a full-width band whose contents are centred to the wide measure, holding
  // the wordmark, which is the way home, the tools running on the swarm (replaced as one by
  // the frontend as they come and go), the link to the configuration page and the mode button.
  protected override def menu: Html of "nav" =
    Nav(`class` = List(TopMenu.menuClass, cls(t"pyro-menubar")))
      ( Div(`class` = cls(t"pyro-menubar-inner"))
          ( A(href = t"$prefix/", `class` = cls(t"pyro-wordmark"))(t"Pyrocosm"),
            Div(id = t"pyro-menubar-tools", `class` = cls(t"pyro-menubar-tools"))
              ( renderer.toolLinks(presence.peers()) ),
            A(href = t"$prefix/config", `class` = cls(t"pyro-menubar-link"))
              ( Phrases.configuration() ),
            languages,
            Button
              ( id = t"pyro-mode",
                `type` = t"button",
                `class` = cls(t"pyro-mode"),
                title = Phrases.mode() )
              (PyrocosmPage.modeIcons*) ) )

  // The global controls other than a field, each an item of the masthead's toolbar.
  private def toolbarItems: List[Html of "li"] =
    interface.controls
    . filter:
        case _: Control.Field => false
        case _                => true

    . map: control0 => Li(`class` = cls(t"pyro-control"))(control(control0))

  // The brand row: the title, the activities' cards — this interface's, then other nodes', each
  // holder replaced as one by the frontend when its cell changes, so both are there even while
  // empty — and the connection indicator; then, when the interface has any, the global
  // controls as a `menu` of commands.
  override def masthead: Html of Flow =
    val brand: Html of Flow =
      Div(`class` = cls(t"pyro-masthead"))
        ( Div(`class` = cls(t"pyro-brand"))
            ( H1(`class` = cls(t"pyro-title"))(renderer.phrase(interface.title)),
              Div(id = t"pyro-activities", `class` = cls(t"pyro-activities"))
                ( renderer.activities(interface.activities()) ),
              Div
                ( id = t"pyro-activities-remote",
                  `class` = List(cls(t"pyro-activities"), cls(t"pyro-activities-remote")) )
                ( renderer.remoteActivities(presence.remote()) ) ),
          Output
            ( id = t"pyro-connection",
              `class` = List(cls(t"pyro-connection"), cls(t"pyro-offline")) )
            ( Phrases.connecting() ) )

    val items = toolbarItems
    if items.nil then brand else Html.Fragment(brand, Menu(`class` = cls(t"pyro-toolbar"))(items*))

  override def verso: Html of Flow = cards(plan.navigation)

  override def recto: Html of Flow =
    if interface.purview.present then Html.Fragment(cards(plan.detail), renderer.purviewPanel)
    else cards(plan.detail)

  // A transcript and the prompt beneath it are one session, shown on one card: the panels
  // within it keep their ids (the frontend patches them by id) but lose their own chrome (the
  // `.pyro-session` rules).
  def content: Html of Flow =
    val matter: Html of Flow =
      Html.Fragment(cards(plan.primary), cards(plan.log), cards(plan.prompt))

    val session: Boolean = !interface.panels.all(_.role != Panel.Role.Transcript)

    if session then Section(`class` = List(cls(t"pyro-panel"), cls(t"pyro-session")))(matter)
    else matter

  // The session this page belongs to, if it has one of its own, for the script to name when it
  // opens its socket; and the prefix it is served under, when there is one.
  protected override def head: Html of Metadata =
    val named: Html of Metadata = session match
      case id: Text => PyrocosmPage.SessionMeta(content = id)
      case _        => Html.Fragment[Metadata]()

    val prefixed: Html of Metadata =
      if prefix.blank then Html.Fragment[Metadata]() else PyrocosmPage.PrefixMeta(content = prefix)

    // The fonts' origins, so the browser opens their connections while it reads the sheet.
    val fonts: Html of Metadata =
      Html.Fragment[Metadata]
        ( Link.Preconnect(href = t"https://fonts.googleapis.com"),
          Link.Preconnect
            ( href = t"https://fonts.gstatic.com", crossorigin = Crossorigin.Anonymous ),
          Link.Preconnect
            ( href = t"https://propensive.dev", crossorigin = Crossorigin.Anonymous ) )

    // The mode the reader chose (or the system's, failing one) is set before the first
    // paint, so a dark page does not flash light.
    val mode: Html of Metadata =
      val chosen: Text = t"localStorage.getItem('pyro-mode')"
      val system: Text = t"(matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'mixed')"
      Script(t"document.documentElement.dataset.mode = $chosen || $system;")

    val script = Script(src = t"$prefix/pyrocosm.js", defer = true)

    // The application's own script, where it has one, after Pyrocosm's, which it may rely on.
    val own: Html of Metadata =
      if !scripted then Html.Fragment[Metadata]()
      else Script(src = t"$prefix/scripts.js", defer = true)

    val phrases: Html of Metadata =
      PyrocosmPage.PhrasesMeta(content = Phrases.scripted.in[Json].show)

    Html.Fragment[Metadata](fonts, mode, script, own, named, prefixed, phrases, super.head)

  // The fonts' import first, as CSS requires; then graffiti's rules; then this page's own.
  protected override def styles: Css = WebStyles.fonts + super.styles + WebStyles.rules(theme)

  // The page as served: graffiti's `html` inlines the stylesheet in a `<style>` element, but
  // this page links it, so a Pyrocosm application is restyled by serving another sheet. The
  // sheet itself is `css`, which the frontend serves at `/pyrocosm.css`. A `styled` page links
  // the application's own sheet after it, at `/styles.css`, whose rules so prevail, and which,
  // being a sheet of its own, may begin with the `@import` of its fonts.
  // The body says which side columns the page has, so the sheet can widen its measure for them.
  def markup: Html of "html" =
    if interface.hints.has[hints.web.Stage.type] then staged else framed

  private def sheets: Html of Metadata =
    val sheet: Html of Metadata = Link.Stylesheet(href = t"$prefix/pyrocosm.css")

    if !styled then sheet
    else Html.Fragment[Metadata](sheet, Link.Stylesheet(href = t"$prefix/styles.css"))

  // A stage: the primary panels' content alone, each in the element its patches replace.
  private def staged: Html of "html" =
    val shown: List[Html of Flow] = plan.primary.map(panelContent)
    val stage: Html of Flow = Div(`class` = cls(t"pyro-stage-content"))(shown*)
    val head0: Html of "head" = Head(Title(pageTitle), sheets, head)
    Html(head0, Body(dir = direction.show, lang = spoken, `class` = cls(t"pyro-stage"))(stage))

  private def framed: Html of "html" =
    val verso: List[Name[CssClass]] =
      if plan.navigation.nil then Nil else List(cls(t"pyro-has-verso"))

    val recto: List[Name[CssClass]] = if hasRecto then List(cls(t"pyro-has-recto")) else Nil
    val sides: List[Name[CssClass]] = verso + recto

    val head0: Html of "head" = Head(Title(pageTitle), sheets, head)
    Html(head0, Body(dir = direction.show, lang = spoken, `class` = sides)(frame))
