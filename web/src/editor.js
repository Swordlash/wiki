// The editor's text: CodeMirror 6 over the page's Markdown, showing it as it
// will look while it is typed (emphasis in italics, strong in bold, headings
// larger, their markers kept but dimmed; code in its own background, fenced
// code highlighted by highlight.js as the page will be; links, quotes and
// lists set off), and nothing else of CodeMirror's but the completion of
// mentions, emoji and the wiki's own markers, with the places of a
// snippet to fill, and the marks of the page's problems: no line numbers,
// no keys of its own but moving, selecting, deleting, undoing, choosing a
// completion, moving between its places, and Enter continuing a list or a
// quotation (markupEnter).
//
// web/bundle.sh bundles this into islands/editor.js, which islands.js
// imports the first time the editor asks for it (wikiIslands.attachEditor),
// so that a reader's page never fetches it.
//
// The Halogen component (Wiki.App.View.Editor) renders a textarea with the
// Markdown, which is what a page rendered ahead shows and what one types into
// until this has loaded, and beside it an empty element it never looks into,
// the host. attach() puts CodeMirror in the host, with the textarea's text,
// selection, focus and scroll, in one task, and the style sheet then hides
// the textarea (.editor-cm:not(:empty) + .editor-text), so the page does not
// move. From then on:
//
// - each change of the text is told to the component by a "wiki-input"
//   event on the host whose detail is the whole text, a string, and whose
//   own property cursorLine is the line, from 1, the cursor is on in that
//   text, told together so that the component never pairs a text with the
//   line of another. The detail keeps its shape for a program of an older
//   release, which a tab opened before the release runs under this
//   script, and which reads the detail as the text. The event is
//   dispatched while the transaction is being applied, so a change made
//   from Haskell (a toolbar command) is in the component before the call
//   that made it returns, as the textarea's input event was;
// - the host carries an object, wikiEditor, that the application's
//   jsbits/editor.js reads the text and the selection from and writes
//   through, rather than the textarea's own;
// - each change of the selection is told by a "wiki-selection" event, whose
//   detail is {from, to} in characters (code points, as Haskell counts), so
//   that the writing assistant can offer to attach it to a message; a
//   cursor that only moves, with nothing selected, says nothing new;
// - the writing assistant's edits are tracked changes (propose): the new
//   text is in the document, so the preview, the draft and a save see it,
//   and is shown on a green ground, with what it replaced shown struck
//   through in red before it and, after it, a control to accept or reject
//   it, which tells the component by a "wiki-decide" event ({id, accept});
//   the component settles changes (settle) as Wiki.Core.Assistant.Edit
//   says, and a "wiki-changes" event, whose detail is how many changes are
//   left, follows every change of that number. The changes follow the text
//   as it is typed around them. Undoing an edit takes its change away with
//   it, and redoing it brings both back; accepting is no edit, so an undo
//   after it undoes the edit itself, as usual.
// - an @ followed by letters, where a mention counts, opens a list of the
//   users whose login or display name starts with the letters
//   (@codemirror/autocomplete, see mentions below). The names come from the
//   backend through the component: a "wiki-mention" event on the host asks
//   for them ({id, letters}), and the component answers through
//   wikiEditor.mentioned(id, people).
// - a colon that starts a word, or "-:" at the start of a line, followed by
//   the letters of an emoji's name, opens a list of emoji in the same
//   completion (see the completion of emoji below). The names come from
//   Haskell (Wiki.Core.Markdown.Emoji), as the users do: a "wiki-emoji"
//   event asks ({id, letters}), and the component answers through
//   wikiEditor.emojied(id, found).
// - [[! and [[/ at the start of a line, and [! on a quotation's first
//   line, open a list of the wiki's own markers and kinds of box in the
//   same completion, and [[ anywhere else a list of the space's pages to
//   link to (see the completion of the wiki's own Markdown below). What
//   opens it, what it offers and what an entry writes (a snippet, with
//   places to fill) are Haskell's (Wiki.Core.Markdown.Complete): a
//   "wiki-complete" event asks ({id, line, before, after, nodes}), and the
//   component answers through wikiEditor.completed(id, found). After [[
//   and two letters, the list has a second group, "In other spaces": the
//   pages of the other spaces the reader may view, which the component
//   looks up on the server ("wiki-complete-elsewhere", answered through
//   wikiEditor.completedElsewhere).
// - the page's problems (WP5.65 of docs/PLAN.md: a formula, a diagram or a
//   picture that cannot be drawn, a broken spoiler or box marker) are
//   diagnostics of @codemirror/lint, set by the component
//   (wikiEditor.problems, through jsbits/editor.js) and never computed here:
//   their ranges underlined in red, a marker in a gutter of their own, the
//   message on hover, and wikiEditor.nextProblem moving to the next one.
// - spoilers fold (WP5.96 of docs/PLAN.md), with CodeMirror's own folding:
//   a block spoiler, from its start marker to its end marker, and a heading
//   spoiler's section. Which lines fold is Haskell's
//   (Wiki.Core.Markdown.Folds), set by the component (wikiEditor.foldable,
//   through jsbits/editor.js) and never computed here: a marker in a
//   gutter of its own folds and unfolds, and so do Ctrl+Shift+[ and
//   Ctrl+Shift+] (Cmd+Alt+[ and Cmd+Alt+] on a Mac) on the cursor's line.
//   The component may fold any ranges of lines too (wikiEditor.fold,
//   unfold and foldedLines). A fold changes what is shown, never the
//   text: it makes no "wiki-input" event.
// - a presentation edited slide by slide (WP5.103) is a list of rows, each
//   a CodeMirror of its own over one slide's range of this one, the master
//   (see attachRow below): one text, one history.
// - the editor's search (WP5.103b) is one search over the whole text, in
//   the raw Markdown and slide by slide, run on the master and asked for
//   by the component's panel (see the search below): a "wiki-matches"
//   event tells the component the matches there are.
// - each change of the cursor's line is told by a "wiki-cursor-line"
//   event, whose detail is the line, from 1, so that the preview of a
//   presentation shows the cursor's slide. After a change of the text it
//   tells the line "wiki-input" told already, which changes nothing.
// - each time one of the editor's views takes the focus (the master, or a
//   row of the slide mode), or a pointer is pressed in its text, a
//   "wiki-text-focus" event on the master's host says so, and the preview
//   in a window of its own is told too: a preview flipped to another slide
//   than the cursor's shows the cursor's again (WP5.149). The press counts
//   because the editor keeps the page's focus while the writer uses the
//   window of the preview: a click back in the text then focuses nothing.
// - once CodeMirror is in place, a "wiki-ready" event on the host says so:
//   the component gives a presentation's rows to it then, which it cannot
//   do before. Its detail is 1 when the text had the focus as CodeMirror
//   took its place (the author was typing in the textarea), 0 otherwise:
//   slide by slide, the master is hidden and cannot take the focus, and
//   the row the cursor is in takes it instead.
//
// The text is never normalised: the document's only line separator is
// "\n", so a "\r" the page holds stays where it is and the text handed back
// is the text given, byte for byte, as Markdown is the source of truth.
import {
  acceptCompletion,
  autocompletion,
  clearSnippet,
  closeCompletion,
  completionKeymap,
  completionStatus,
  currentCompletions,
  hasNextSnippetField,
  insertCompletionText,
  nextSnippetField,
  pickedCompletion,
  prevSnippetField,
  snippet,
  snippetKeymap,
} from "@codemirror/autocomplete";
import { Annotation, ChangeSet, CharCategory, Compartment, EditorSelection, EditorState, Prec, StateEffect, StateField, Transaction, findClusterBreak } from "@codemirror/state";
import { Decoration, EditorView, ViewPlugin, WidgetType, keymap } from "@codemirror/view";
import { history, historyKeymap, insertNewline, invertedEffects, isolateHistory, redo, redoSelection, standardKeymap, undo, undoSelection } from "@codemirror/commands";
import {
  Language,
  LanguageSupport,
  codeFolding,
  ensureSyntaxTree,
  foldCode,
  foldEffect,
  foldGutter,
  foldKeymap,
  foldNodeProp,
  foldService,
  foldedRanges,
  syntaxHighlighting,
  syntaxTree,
  unfoldCode,
  unfoldEffect,
} from "@codemirror/language";
// The language alone, not markdown(): that brings HTML's, CSS's and
// JavaScript's parsers for HTML in a page, list continuation on Enter and
// tag completion, none of which the editor wants: Enter in a list is the
// wiki's own (markupEnter below).
import { markdownLanguage } from "@codemirror/lang-markdown";
import { tagHighlighter, tags } from "@lezer/highlight";
import { forEachDiagnostic, lintGutter, nextDiagnostic, setDiagnostics, setDiagnosticsEffect } from "@codemirror/lint";
import { SearchQuery } from "@codemirror/search";

// What each piece of Markdown's syntax is drawn as: classes of web/style.css,
// stable, so that the tests and the style sheet can name them. A marker
// (`**`, `#`, `>`, a list's bullet, a fence) is cm-md-syntax, besides the
// class of what it marks.
const highlighter = tagHighlighter([
  { tag: tags.heading1, class: "cm-md-heading cm-md-h1" },
  { tag: tags.heading2, class: "cm-md-heading cm-md-h2" },
  { tag: tags.heading3, class: "cm-md-heading cm-md-h3" },
  { tag: tags.heading4, class: "cm-md-heading cm-md-h4" },
  { tag: tags.heading5, class: "cm-md-heading cm-md-h5" },
  { tag: tags.heading6, class: "cm-md-heading cm-md-h6" },
  { tag: tags.strong, class: "cm-md-strong" },
  { tag: tags.emphasis, class: "cm-md-emphasis" },
  { tag: tags.strikethrough, class: "cm-md-strike" },
  { tag: tags.monospace, class: "cm-md-code" },
  { tag: tags.link, class: "cm-md-link" },
  { tag: tags.url, class: "cm-md-url" },
  { tag: tags.quote, class: "cm-md-quote" },
  { tag: tags.processingInstruction, class: "cm-md-syntax" },
  { tag: tags.labelName, class: "cm-md-label" },
  { tag: tags.contentSeparator, class: "cm-md-rule" },
  { tag: tags.comment, class: "cm-md-comment" },
  { tag: tags.escape, class: "cm-md-syntax" },
]);

// Classes by node rather than by highlighting tag, for what a tag cannot say:
// a whole line's background or border (a fenced block, a quote), a list's
// bullet set off rather than dimmed as other markers are, and HTML tags
// dimmed.
const lineClasses = { FencedCode: "cm-md-codeblock", CodeBlock: "cm-md-codeblock", Blockquote: "cm-md-quoteline" };
const markClasses = { ListMark: "cm-md-bullet", TaskMarker: "cm-md-task", HTMLTag: "cm-md-html", HTMLBlock: "cm-md-html" };

// Fenced code by language, as the page's highlight.js colours it: the code
// is highlighted whole (a language's syntax runs across lines), the result
// kept for the next pass, since a keystroke elsewhere leaves the block as it
// was. `codeTokens(language, code)` gives [from, to, classes] in the code.
const codeCache = new Map();
const tokensOf = (codeTokens, language, code) => {
  const key = `${language}\u0000${code}`;
  let tokens = codeCache.get(key);
  if (tokens === undefined) {
    try {
      tokens = codeTokens(language, code);
    } catch {
      tokens = [];
    }
    if (codeCache.size >= 64) codeCache.delete(codeCache.keys().next().value);
    codeCache.set(key, tokens);
  }
  return tokens;
};

const decorationsOf = (view, codeTokens) => {
  const { state } = view;
  const ranges = [];
  const lined = new Set();
  const lines = (from, to, cls) => {
    for (let at = from; at <= to; ) {
      const line = state.doc.lineAt(at);
      const key = `${line.from}:${cls}`;
      if (!lined.has(key)) {
        lined.add(key);
        ranges.push(Decoration.line({ class: cls }).range(line.from));
      }
      at = line.to + 1;
    }
  };
  for (const { from, to } of view.visibleRanges) {
    syntaxTree(state).iterate({
      from,
      to,
      enter: (node) => {
        const line = lineClasses[node.name];
        if (line) lines(node.from, node.to, line);
        const mark = markClasses[node.name];
        if (mark && node.to > node.from) ranges.push(Decoration.mark({ class: mark }).range(node.from, node.to));
        if (node.name === "FencedCode") {
          const info = node.node.getChild("CodeInfo");
          const text = node.node.getChild("CodeText");
          const language = info ? state.sliceDoc(info.from, info.to).trim().split(/\s+/)[0] : "";
          if (language && text && text.to > text.from) {
            for (const [start, end, classes] of tokensOf(codeTokens, language, state.sliceDoc(text.from, text.to))) {
              ranges.push(Decoration.mark({ class: classes }).range(text.from + start, text.from + end));
            }
          }
        }
      },
    });
  }
  return Decoration.set(ranges, true);
};

const decorations = (codeTokens) =>
  ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.decorations = decorationsOf(view, codeTokens);
      }
      update(update) {
        if (update.docChanged || update.viewportChanged || syntaxTree(update.startState) !== syntaxTree(update.state)) {
          this.decorations = decorationsOf(update.view, codeTokens);
        }
      }
    },
    { decorations: (plugin) => plugin.decorations },
  );

// How many characters (code points) the first `units` UTF-16 units of a
// text hold: what Haskell's Text counts.
// The UTF-16 position of a number of characters (code points) into a text,
// as far as the text goes: the inverse of characters below.
const unitsOf = (text, count) => {
  let at = 0;
  for (let n = 0; n < count && at < text.length; n++) at += text.codePointAt(at) > 0xffff ? 2 : 1;
  return at;
};

const characters = (text, units) => {
  let count = 0;
  for (let at = 0; at < units && at < text.length; at++) {
    const code = text.charCodeAt(at);
    if (code >= 0xd800 && code <= 0xdbff && at + 1 < units) at++;
    count++;
  }
  return count;
};

// The writing assistant's tracked changes: {id, from, to, removed}, the
// text from..to (UTF-16 units) being what an edit put in, and `removed`
// what was there before it. They never overlap (Wiki.Core.Assistant.Edit
// takes in the ones an edit touches).
const addChange = StateEffect.define({
  map: (change, mapping) => moved(change, mapping),
});
const dropChanges = StateEffect.define();

// A change through an edit of the text: text typed at either end of it
// stays outside it.
const moved = (change, mapping) => {
  const from = mapping.mapPos(change.from, 1);
  return { ...change, from, to: Math.max(from, mapping.mapPos(change.to, -1)) };
};

class RemovedText extends WidgetType {
  constructor(text) {
    super();
    this.text = text;
  }
  eq(other) {
    return other.text === this.text;
  }
  toDOM() {
    const removed = document.createElement("del");
    removed.className = "cm-wiki-removed";
    removed.textContent = this.text;
    return removed;
  }
}

// Accept and reject, after a change. The buttons tell the component, which
// decides; a mousedown on them neither moves the cursor nor takes the focus
// from the text.
class ChangeControls extends WidgetType {
  constructor(id, host) {
    super();
    this.id = id;
    this.host = host;
  }
  eq(other) {
    return other.id === this.id;
  }
  toDOM() {
    const controls = document.createElement("span");
    controls.className = "cm-wiki-change-controls";
    controls.dataset.change = String(this.id);
    for (const [accept, label, mark] of [
      [true, "Accept this change", "\u2713"],
      [false, "Reject this change", "\u2715"],
    ]) {
      const button = document.createElement("button");
      button.type = "button";
      button.className = accept ? "cm-wiki-change-accept" : "cm-wiki-change-reject";
      button.title = label;
      button.setAttribute("aria-label", label);
      button.textContent = mark;
      button.addEventListener("mousedown", (event) => event.preventDefault());
      button.addEventListener("click", (event) => {
        event.preventDefault();
        this.host.dispatchEvent(new CustomEvent("wiki-decide", { detail: { id: this.id, accept } }));
      });
      controls.append(button);
    }
    return controls;
  }
  ignoreEvent() {
    return true;
  }
}

// A change's marks: what it replaced, struck through before it, the text
// it put in, and its controls after it. A row of the slide mode shows the
// part of a change in its range (rowChanges): what it replaced only where
// the change starts in the row, and its controls only where it ends there.
const changeDecorations = (changes, host) =>
  Decoration.set(
    changes.flatMap((change) => [
      ...(change.removed !== "" ? [Decoration.widget({ widget: new RemovedText(change.removed), side: -1 }).range(change.from)] : []),
      ...(change.to > change.from ? [Decoration.mark({ class: "cm-wiki-inserted", attributes: { "data-change": String(change.id) } }).range(change.from, change.to)] : []),
      ...(change.controls === false ? [] : [Decoration.widget({ widget: new ChangeControls(change.id, host), side: 1 }).range(change.to)]),
    ]),
    true,
  );

// The field the changes are kept in, and what undo and redo do with them:
// an edit undone takes its change away (and gives back those it took in),
// and an edit that dropped changes (a rejection) gives them back undone.
const tracking = (host) => {
  const field = StateField.define({
    create: () => [],
    update(changes, tr) {
      let next = tr.docChanged ? changes.map((change) => moved(change, tr.changes)) : changes;
      for (const effect of tr.effects) {
        if (effect.is(dropChanges)) next = next.filter((change) => !effect.value.includes(change.id));
        else if (effect.is(addChange)) next = [...next.filter((change) => change.id !== effect.value.id), effect.value];
      }
      // A change whose text was all deleted and that replaced nothing is
      // none.
      return next.filter((change) => change.to > change.from || change.removed !== "");
    },
    provide: (f) => EditorView.decorations.from(f, (changes) => changeDecorations(changes, host)),
  });
  const inverted = invertedEffects.of((tr) => {
    const effects = [];
    for (const effect of tr.effects) {
      if (effect.is(addChange)) effects.push(dropChanges.of([effect.value.id]));
      else if (effect.is(dropChanges)) {
        for (const change of tr.startState.field(field)) {
          if (effect.value.includes(change.id)) effects.push(addChange.of(change));
        }
      }
    }
    return effects;
  });
  return { field, extensions: [field, inverted] };
};

// TeX math, as the wiki reads it (Wiki.Core.Markdown.Ast: commonmark's
// $...$ and $$...$$, and Wiki.Core.Markdown.TexMath's \(...\) and \[...\]),
// as a node of the syntax tree, TeXMath, which the Markdown language of
// CodeMirror has none of. No package on npm adds math to @lezer/markdown,
// so this is the smallest extension that does: two inline parsers, which
// follow the Haskell parsers' rules, so that the completion of mentions
// knows where a mention does not count.
const isBlank = (c) => c === 32 || c === 9 || c === 10 || c === 13;
const isDigit = (c) => c >= 48 && c <= 57;

// $...$ and $$...$$ (commonmark-extensions' parseMath): inline math does
// not start with a blank, end with one, or end before a digit ($5); a
// backslash takes the character after it; braces nest, and a $ inside
// braces does not close. In display math a single $ is content.
const dollarMath = (cx, next, start) => {
  if (next !== 36) return -1;
  let at = start + 1;
  const display = cx.char(at) === 36;
  if (display) at++;
  else if (at >= cx.end || isBlank(cx.char(at))) return -1;
  const from = at;
  for (let depth = 0; at < cx.end; at++) {
    const c = cx.char(at);
    if (c === 92) at++;
    else if (c === 123) depth++;
    else if (c === 125) {
      if (depth === 0) return -1;
      depth--;
    } else if (c === 36 && depth === 0) {
      if (display) {
        if (cx.char(at + 1) === 36) return cx.addElement(cx.elt("TeXMath", start, at + 2));
      } else {
        if (at === from || isBlank(cx.char(at - 1)) || isDigit(cx.char(at + 1))) return -1;
        return cx.addElement(cx.elt("TeXMath", start, at + 1));
      }
    }
  }
  return -1;
};

// \(...\) and \[...\] (TexMath's texMath): up to the first closer, a
// backslash taking the character after it, and not only blanks between.
const backslashMath = (cx, next, start) => {
  if (next !== 92) return -1;
  const open = cx.char(start + 1);
  const close = open === 40 ? 41 : open === 91 ? 93 : -1;
  if (close < 0) return -1;
  let blank = true;
  for (let at = start + 2; at < cx.end; at++) {
    const c = cx.char(at);
    if (c === 92) {
      if (cx.char(at + 1) === close) return blank ? -1 : cx.addElement(cx.elt("TeXMath", start, at + 2));
      blank = false;
      at++;
    } else if (!isBlank(c)) blank = false;
  }
  return -1;
};

const texMath = {
  defineNodes: ["TeXMath"],
  // Before Escape, which would otherwise read \( and \[ as escaped
  // brackets, as the Haskell spec comes before commonmark's own.
  parseInline: [
    { name: "TeXMathBackslash", parse: backslashMath, before: "Escape" },
    { name: "TeXMathDollar", parse: dollarMath, before: "Escape" },
  ],
};

// CodeMirror's Markdown folds every paragraph, list, quotation, fence and
// table (its foldNodeProp). The editor folds spoilers only (see the folds
// below), so every node of the tree is given a fold of none.
const noFold = () => null;
const noSyntaxFolds = { props: [foldNodeProp.add(() => noFold)] };

// The wiki reads no setext heading (a line of text with a line of - or =
// under it): headings are written with #. So CodeMirror's parser of them
// is removed, and a line of - or = under a paragraph is the paragraph's
// text, or a rule for three dashes or more, as the wiki reads it.
const noSetextHeadings = { remove: ["SetextHeading"] };

// The wiki's Markdown: CodeMirror's (GFM) with the math above, without its
// folds and without setext headings.
const wikiMarkdown = new Language(markdownLanguage.data, markdownLanguage.parser.configure([texMath, noSyntaxFolds, noSetextHeadings]), [], "markdown");

// The folds the editor offers (WP5.96 of docs/PLAN.md): the spoilers'
// ranges of lines, as Haskell finds them with the wiki's own parser
// (Wiki.Core.Markdown.Folds), each kept as {from, to}, the end of its first
// line and the end of its last, so that a fold leaves its first line in
// sight. They are set for the text they were found in (offerFolds), and
// follow each change of the text until the next ones come: text typed at
// the end of a first line stays before its fold, and text typed inside a
// spoiler's lines stays inside its range, so that its marker stays while
// the author types there. A change that makes a range's first line another
// (breaksLine, below) drops the range until then: its marker would be on
// another line.
const offerFolds = StateEffect.define();

const offered = StateField.define({
  create: () => [],
  update(ranges, tr) {
    for (const effect of tr.effects) if (effect.is(offerFolds)) return effect.value;
    if (!tr.docChanged) return ranges;
    return ranges
      .filter((range) => !breaksLine(tr.changes, tr.startState.doc.lineAt(range.from).from, range.from))
      .map((range) => ({ from: tr.changes.mapPos(range.from, 1), to: tr.changes.mapPos(range.to, -1) }))
      .filter((range) => range.to > range.from);
  },
});

// Ranges of lines given as JSON [[first, last]], or [] for anything else.
const parsedRanges = (json) => {
  try {
    const ranges = JSON.parse(json);
    return Array.isArray(ranges) ? ranges.filter((range) => Array.isArray(range) && range.length === 2) : [];
  } catch {
    return [];
  }
};

// A range of lines (from 1, both included) as a fold's {from, to}, or null
// for lines the text does not have or a range of one line.
const linesRange = (doc, first, last) =>
  Number.isInteger(first) && Number.isInteger(last) && first >= 1 && last > first && last <= doc.lines
    ? { from: doc.line(first).to, to: doc.line(last).to }
    : null;

// A transaction of the component's own folding (wikiEditor.fold and
// unfold).
const byProgram = Annotation.define();

// The folds of a state, as [[first, last]], lines from 1, in the order of
// the text.
const foldedLinesOf = (state) => {
  const found = [];
  foldedRanges(state).between(0, state.doc.length, (from, to) => {
    found.push([state.doc.lineAt(from).number, state.doc.lineAt(to).number]);
  });
  return found;
};

// The gutter's markers and the keys ask CodeMirror which range a line
// folds: the one offered that starts at the line's end.
const offeredFold = foldService.of((state, lineStart, lineEnd) => {
  for (const range of state.field(offered)) {
    if (range.from === lineEnd && range.to > lineEnd) return { from: lineEnd, to: range.to };
  }
  return null;
});

// The mark a fold leaves at the end of its first line: three dots, which a
// click unfolds, read out as how many lines are hidden.
const foldMark = (view, onclick, hidden) => {
  const mark = document.createElement("span");
  mark.className = "cm-foldPlaceholder cm-wiki-folded";
  mark.textContent = "\u2026";
  const label = hidden === 1 ? "1 line hidden, click to show it" : `${hidden} lines hidden, click to show them`;
  mark.title = label;
  mark.setAttribute("role", "button");
  mark.setAttribute("aria-label", label);
  mark.onclick = onclick;
  return mark;
};

// The gutter's marker: an open fold can be closed, a closed one opened.
const foldMarker = (open) => {
  const marker = document.createElement("span");
  marker.className = open ? "cm-wiki-fold-open" : "cm-wiki-fold-closed";
  marker.textContent = open ? "\u2304" : "\u203a";
  marker.title = open ? "Fold" : "Unfold";
  return marker;
};

// A fold belongs to its first line, the line it was made on, which runs
// from `lineStart` to `from` (the fold's start). Whether a change of the
// text makes that line another: a line break put anywhere in it, at its
// start and its end too, or one taken away before it (the line joined to
// the one above). The fold would then start on another line than the one
// it was made on. Text typed or deleted in the line without a line break
// leaves it the same line.
const breaksLine = (changes, lineStart, from) => {
  let broken = false;
  changes.iterChanges((changedFrom, changedTo, _from, _to, inserted) => {
    if (changedFrom <= from && changedTo >= lineStart && (inserted.lines > 1 || changedFrom < lineStart)) broken = true;
  });
  return broken;
};

// Whether a change of the text touches a fold's range {from, to} in `doc`,
// the text before the change: its hidden part, its end, or its first line
// as breaksLine says.
const touches = (changes, doc, from, to) => {
  let touched = false;
  changes.iterChangedRanges((changedFrom, changedTo) => {
    if (changedFrom <= to && changedTo > from) touched = true;
  });
  return touched || breaksLine(changes, doc.lineAt(from).from, from);
};

// A change of the text that touches a fold opens it, so that no hidden text
// changes unseen and no fold is left on lines other than the ones it was
// made on: whatever made the change, typing, a paste, a toolbar command,
// the assistant, an undo. CodeMirror itself opens a fold whose inside a
// deletion touches, or the cursor enters. This also opens one at its end:
// text typed after the mark (where End puts the cursor on a folded line)
// would go on the fold's last line, which is hidden, and Backspace at the
// start of the line after it would join that line to the hidden one. A
// change elsewhere moves the fold with its lines.
const openTouchedFolds = EditorState.transactionExtender.of((tr) => {
  if (!tr.docChanged) return null;
  const effects = [];
  foldedRanges(tr.startState).between(0, tr.startState.doc.length, (from, to) => {
    if (!touches(tr.changes, tr.startState.doc, from, to)) return;
    const range = { from: tr.changes.mapPos(from, 1), to: tr.changes.mapPos(to, -1) };
    if (range.to > range.from) effects.push(unfoldEffect.of(range));
  });
  return effects.length > 0 ? { effects } : null;
});

// Folding, as one extension: the ranges offered, CodeMirror's folds with
// the mark above, and its gutter, which looks again whenever the ranges
// offered change. Of the library's keys, those that fold and unfold the
// cursor's line: the two that fold and unfold everything are Ctrl+Alt+[
// and Ctrl+Alt+], which AltGr sends on Windows, where several layouts type
// a bracket with it.
const foldKeys = foldKeymap.filter((binding) => binding.run === foldCode || binding.run === unfoldCode);

const folding = [
  offered,
  offeredFold,
  openTouchedFolds,
  codeFolding({
    preparePlaceholder: (state, range) => state.doc.lineAt(range.to).number - state.doc.lineAt(range.from).number,
    placeholderDOM: foldMark,
  }),
  foldGutter({
    markerDOM: foldMarker,
    foldingChanged: (update) => update.startState.field(offered) !== update.state.field(offered),
  }),
];

// The selection, kept in sight while the text does not have the focus
// (issue #120): the browser shows a selection only where the focus is, so
// selecting lines and then writing to the assistant about them would hide
// them, though the assistant still has them. While the editor is not
// focused, each selected range is marked, and the style sheet gives it the
// look of a selection; with the focus back, the browser's own shows again.
const keptMark = Decoration.mark({ class: "cm-wiki-kept-selection" });

const keptSelectionOf = (view) =>
  view.hasFocus ? Decoration.none : Decoration.set(view.state.selection.ranges.filter((range) => !range.empty).map((range) => keptMark.range(range.from, range.to)));

const keptSelection = ViewPlugin.fromClass(
  class {
    constructor(view) {
      this.decorations = keptSelectionOf(view);
    }
    update(update) {
      if (update.focusChanged || update.selectionSet || update.docChanged) this.decorations = keptSelectionOf(update.view);
    }
  },
  { decorations: (plugin) => plugin.decorations },
);

// For the browser tests: the focus each view's plugins were last told of,
// and the tests' waits for it. CodeMirror tells its plugins of a change of
// the focus on a timer of its own, ten milliseconds after the browser's
// focus or blur, and keptSelection redraws then. The program does not know
// of that timer, and view.hasFocus reads the browser's focus at once, so a
// test waits here instead (focusTaken, below). `focusTold` holds, by view,
// whether the last update that told of the focus found the view focused;
// `focusWaits` holds the waits, each with the focus it waits for.
const focusTold = new WeakMap();
const focusWaits = new WeakMap();

const focusTelling = ViewPlugin.fromClass(
  class {
    constructor(view) {
      focusTold.set(view, view.hasFocus);
    }
    update(update) {
      if (!update.focusChanged) return;
      const focused = update.view.hasFocus;
      focusTold.set(update.view, focused);
      const waits = focusWaits.get(update.view) ?? [];
      focusWaits.set(update.view, waits.filter((wait) => wait.focused !== focused));
      for (const wait of waits) if (wait.focused === focused) wait.resolve();
    }
  },
);

// A promise of the moment a view's plugins have been told that it has the
// focus (`focused` true) or has lost it (false): at once when the last
// change they were told of says so already.
const focusTaken = (view, focused) =>
  focusTold.get(view) === focused ? Promise.resolve() : new Promise((resolve) => focusWaits.set(view, [...(focusWaits.get(view) ?? []), { focused, resolve }]));

// The same in a row of the slide mode (attachRow): the selection marked is
// the master's, the one the assistant has, where it lies in the row, and
// not the row's own. A row keeps its own selection when the focus goes to
// another row, but the master's moves to that other row then, and the
// first row shows nothing. The master tells each row to look again
// (keptRefresh) when its selection or text changes (rowsSync).
const keptRefresh = StateEffect.define();

const keptInRow = (masterView, key) => {
  const marks = (view) => {
    const range = rangeOf(masterView.state, key);
    if (view.hasFocus || range === null) return Decoration.none;
    const length = view.state.doc.length;
    const found = [];
    for (const r of masterView.state.selection.ranges) {
      const from = Math.max(r.from, range.from) - range.from;
      const to = Math.min(r.to, range.to) - range.from;
      if (from < to && to <= length) found.push(keptMark.range(from, to));
    }
    return Decoration.set(found, true);
  };
  return ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.decorations = marks(view);
      }
      update(update) {
        const told = update.transactions.some((tr) => tr.effects.some((e) => e.is(keptRefresh)));
        if (told || update.focusChanged || update.selectionSet || update.docChanged) this.decorations = marks(update.view);
      }
    },
    { decorations: (plugin) => plugin.decorations },
  );
};

// What the master and the rows of the slide mode share as typing fields:
// the attributes that let the browser check and correct the words, and the
// guard that leaves files dropped or pasted to the component, which
// attaches them (the drop's and the paste's listeners on the panes);
// CodeMirror would put a dropped file's text in, or a pasted file's name.
const wordAttributes = { spellcheck: "true", autocapitalize: "sentences", autocorrect: "on" };

const filesLeftToPanes = EditorView.domEventHandlers({
  drop: (event) => Boolean(event.dataTransfer?.files?.length),
  paste: (event) => Boolean(event.clipboardData?.files?.length),
});

// Inline math left open on its line (issue #120): a $ or a \( that nothing
// closes on the same line is underlined in red from there to the line's
// end, as a misspelt word is, with a title that says why. The wiki's parser
// reads such a formula on to a dollar on a later line of the paragraph,
// taking the text between as TeX, or else leaves the delimiter as text;
// neither is what was meant. In the syntax tree that is a TeXMath node that
// opens with $ or \( and ends on a later line, an Escape node that is a
// lone \( (one that no \) closes), or a $ in text that starts no node,
// where a formula may start: not before a blank or a price ($5 and $10,
// but not $2x), not in $$, and not in code, a link's address or title or
// HTML (the nodes of notMentions, and LinkTitle). Display math, $$ and \[, may take several lines,
// and is left alone. Only the lines on screen are looked at, each whole.
// An amount of money after a dollar: a number with nothing after it that
// would make it a formula's start ($5, $10.50, $1,000 and then a word, a
// punctuation mark or the line's end). $2x + y and $2 + x are formulas.
const isPrice = (rest) => {
  const number = /^\d(?:[\d,]|\.(?=\d))*/.exec(rest);
  if (number === null) return false;
  const after = rest.slice(number[0].length);
  // Straight after the number: the end, or punctuation ($5, $5.).
  if (/^($|[.,;:!?)\]])/.test(after)) return true;
  // After spaces: a word goes on the sentence ($5 and $10), an operator, a
  // command or a digit goes on a formula ($2 + x, $2 \times x).
  return /^\s+($|[^\s+\-*/=<>^_\\\d(|])/.test(after);
};

const unclosedMark = Decoration.mark({ class: "cm-wiki-unclosed-math", attributes: { title: "This formula is not closed on its line." } });

const unclosedMathOf = (view) => {
  const { state } = view;
  const ranges = [];
  const marked = new Set();
  const mark = (at) => {
    const line = state.doc.lineAt(at);
    if (marked.has(line.number) || line.to <= at) return;
    marked.add(line.number);
    ranges.push(unclosedMark.range(at, line.to));
  };
  for (const visible of view.visibleRanges) {
    // Whole lines: a range on screen can start or end inside a long wrapped
    // line, and the scan for a lone $ below reads whole lines, so the nodes
    // it skips must be collected over the same whole lines.
    const from = state.doc.lineAt(visible.from).from;
    const to = state.doc.lineAt(visible.to).to;
    const skipped = [];
    syntaxTree(state).iterate({
      from,
      to,
      enter: (node) => {
        if (node.name === "TeXMath") {
          const opener = state.sliceDoc(node.from, node.from + 2);
          const display = opener === "$$" || opener === "\\[";
          if (!display && state.doc.lineAt(node.from).number !== state.doc.lineAt(node.to).number) mark(node.from);
        } else if (node.name === "Escape") {
          if (state.sliceDoc(node.from, node.to) === "\\(") mark(node.from);
        } else if (!notMentions.has(node.name) && node.name !== "LinkTitle") return undefined;
        skipped.push([node.from, node.to]);
        return false;
      },
    });
    // The skipped nodes come in document order and do not overlap (the
    // traversal does not enter them), as the dollars below do: one cursor
    // walks both, so a long line full of formulas is read once.
    let next = 0;
    for (let pos = from; pos <= to; ) {
      const line = state.doc.lineAt(pos);
      const text = line.text;
      for (let i = 0; i < text.length && !marked.has(line.number); i++) {
        if (text[i] !== "$") continue;
        if (text[i + 1] === "$") {
          i++;
          continue;
        }
        const at = line.from + i;
        while (next < skipped.length && skipped[next][1] <= at) next++;
        if (next < skipped.length && skipped[next][0] <= at) continue;
        if (i + 1 < text.length && !/\s/.test(text[i + 1]) && !isPrice(text.slice(i + 1, i + 40))) mark(at);
      }
      pos = line.to + 1;
    }
  }
  return Decoration.set(ranges, true);
};

const unclosedMath = ViewPlugin.fromClass(
  class {
    constructor(view) {
      this.decorations = unclosedMathOf(view);
    }
    update(update) {
      if (update.docChanged || update.viewportChanged || syntaxTree(update.startState) !== syntaxTree(update.state)) {
        this.decorations = unclosedMathOf(update.view);
      }
    }
  },
  { decorations: (plugin) => plugin.decorations },
);

// The completion of mentions. Wiki.Core.Markdown.Mention says what a
// mention is: an @ that starts a word (not after a letter, a digit, a mark
// or one of . _ - + / @), followed by a login's characters (letters,
// digits, marks, _ . -). Wiki.Core.Markdown.Ast takes none in code, links,
// embeds, HTML or math: the syntax tree's nodes for them are in
// notMentions, and links and embeds are checked by isLink.
const notMentions = new Set([
  "InlineCode",
  "FencedCode",
  "CodeBlock",
  "Autolink",
  "URL",
  "LinkReference",
  "HTMLTag",
  "HTMLBlock",
  "Comment",
  "CommentBlock",
  "ProcessingInstruction",
  "ProcessingInstructionBlock",
  "TeXMath",
]);
const typedMention = /@[\p{L}\p{N}\p{M}_.-]+$/u;
// The character before the @, read as a whole code point: the two units
// of a character beyond the Basic Multilingual Plane are one letter.
const wordBefore = /[\p{L}\p{N}\p{M}._+\/@-]$/u;

// A reference's label as CommonMark matches it: case folded, its white
// space made one space.
const labelKey = (label) => label.trim().replace(/\s+/g, " ").toLowerCase();

// The labels the document defines ([label]: destination), found where
// blocks are: a paragraph, a heading or code holds none.
const definedLabels = (state, tree = syntaxTree(state)) => {
  const labels = new Set();
  tree.iterate({
    enter: (node) => {
      if (node.name === "LinkReference") {
        const label = node.node.getChild("LinkLabel");
        if (label) labels.add(labelKey(state.sliceDoc(label.from + 1, label.to - 1)));
        return false;
      }
      if (/^(Paragraph|ATXHeading|FencedCode|CodeBlock|HTMLBlock|Table)/.test(node.name)) return false;
      return undefined;
    },
  });
  return labels;
};

// Whether a Link or Image node of CodeMirror's tree is one for the wiki's
// renderer too. CodeMirror makes one of every [text], but CommonMark only
// of [text](destination), of [text][label] or [text] whose label the
// document defines, and the wiki also of [[page]] (commonmark-extensions'
// wiki links); any other [text] is text, where a mention counts.
const isLink = (state, node, labels) => {
  const marks = node.getChildren("LinkMark").map((mark) => state.sliceDoc(mark.from, mark.to));
  if (marks.includes("(")) return true;
  if (state.sliceDoc(node.from - 1, node.from) === "[" && state.sliceDoc(node.to, node.to + 1) === "]") return true;
  const label = node.getChild("LinkLabel");
  const textFrom = node.name === "Image" ? node.from + 2 : node.from + 1;
  const textTo = marks.length > 1 ? node.getChildren("LinkMark")[1].from : node.to - 1;
  const labelText = label && label.to - label.from > 2 ? state.sliceDoc(label.from + 1, label.to - 1) : state.sliceDoc(textFrom, textTo);
  return labels().has(labelKey(labelText));
};

// Whether a mention may be completed at a position: not inside any node
// of notMentions, nor inside a link or an embed. `at` is where to ask
// (wholeAt): the whole document, whose definitions say which [text] is a
// link.
const mentionCounts = (at) => {
  const { state, pos, tree } = at;
  let defined = null;
  const labels = () => (defined ??= definedLabels(state, tree));
  for (let node = tree.resolveInner(pos, -1); node; node = node.parent) {
    if (notMentions.has(node.name)) return false;
    if ((node.name === "Link" || node.name === "Image") && isLink(state, node, labels)) return false;
    if (node.type.isTop) break;
  }
  return true;
};

// How long an answer from the component is waited for before the list is
// given up. An answer that comes later is still kept for the next time.
const answerTime = 10_000;

// Each question to the component has its own number, for every editor of
// the page, so that an answer meant for an editor that has gone (the page
// was loaded again) is not taken for an answer to a new one.
let questions = 0;

// The questions one editor asks the component by an event on the host
// (`eventName`, with the detail {id, letters}), and the answers, by the
// letters asked about. `answers` keeps what the component answered, by
// the letters as they were typed (a server on SQLite tells "Łu" from "łu"),
// for as long as the editor lives, so that typing a letter and deleting it
// asks nothing again. An answer of null (the backend failed) is not kept.
// `asking` holds the questions not yet answered, so that the same letters
// typed again while the first question is out wait for it rather than ask
// again; a question leaves it when it is answered, or after answerTime,
// when it is asked again the next time. `waiting` holds each question's
// answer until it comes, even after answerTime. The library waits a
// moment after the last key before it asks a source (its
// activateOnTypingDelay), so a name typed quickly is asked about once.
//
// The list of the wiki's own Markdown asks with a detail of its own, the
// cursor's place ({id, line, before, nodes}), by a key made of it; its
// answers are not kept (`keep` false), since the same line may be answered
// otherwise once the text above it has changed.
const asker = (host, eventName, keep = true) => {
  const answers = new Map();
  const asking = new Map();
  const waiting = new Map();
  // The question out for each key, its number and the view that asked
  // it, for abandonFrom.
  const numbers = new Map();
  // giveUp ends the question with this number, if it is still out, without
  // the component's answer: the component is told
  // ("<eventName>-abandoned", {id}), so that it does nothing more for the
  // question (the lookup of other spaces' pages sends no letters of it),
  // and the wait for its answer ends with nothing. A question ends either
  // with the component's answer or here, so none ends without the
  // component knowing.
  const giveUp = (id) => {
    const answer = waiting.get(id);
    if (answer === undefined) return;
    host.dispatchEvent(new CustomEvent(`${eventName}-abandoned`, { detail: { id } }));
    answer(null);
  };
  const ask = (letters, detail = { letters }, view = null) => {
    if (answers.has(letters)) return Promise.resolve(answers.get(letters));
    let question = asking.get(letters);
    if (question === undefined) {
      const id = ++questions;
      question = new Promise((resolve) => {
        const timer = setTimeout(() => {
          if (asking.get(letters) === question) asking.delete(letters);
          resolve(null);
        }, answerTime);
        waiting.set(id, (found) => {
          clearTimeout(timer);
          waiting.delete(id);
          if (asking.get(letters) === question) asking.delete(letters);
          if (numbers.get(letters)?.id === id) numbers.delete(letters);
          if (found !== null && keep) answers.set(letters, found);
          resolve(found);
        });
      });
      asking.set(letters, question);
      numbers.set(letters, { id, view });
      host.dispatchEvent(new CustomEvent(eventName, { detail: { id, ...detail } }));
    }
    return question;
  };
  // The editor goes (closed, or replaced by another CodeMirror on the same
  // host): every question still out is given up.
  const stop = () => {
    for (const id of [...waiting.keys()]) giveUp(id);
  };
  // Every question a view asked that is still out is given up.
  const abandonFrom = (view) => {
    for (const { id, view: asking } of [...numbers.values()]) if (asking === view) giveUp(id);
  };
  return { ask, answer: (id, found) => waiting.get(id)?.(found), abandonFrom, stop };
};

// The answer to a source's question, or null once the library has given up
// on the list it was for (more was typed). The question stays out for the
// next time the same letters are typed.
const unlessAborted = (context, asked) =>
  Promise.race([asked, new Promise((resolve) => context.addEventListener("abort", () => resolve(null)))]);

// Where a completion's context is read, {state, pos, tree}: the view's own
// state, or for a row of the slide mode (attachRow) the master's, at the
// row's place in the whole text. A row's text alone does not say whether
// [text] is a link (its label may be defined on another slide), nor
// whether the row is inside a fence a slide above left open. The master's
// tree is parsed to the end first: the master is hidden, and parses only
// as it is idle. When the master does not hold the row's text (a moment
// between the two), the row's own state is read.
const wholeAt = (host, context) => {
  const own = { state: context.state, pos: context.pos, tree: syntaxTree(context.state) };
  const editor = host.wikiEditor;
  const { view } = context;
  if (!editor || !view || view === editor.view) return own;
  let key;
  for (const [k, v] of host.wikiRows ?? []) if (v === view) key = k;
  const master = editor.view.state;
  const range = key === undefined ? null : rangeOf(master, key);
  if (range === null || master.sliceDoc(range.from, range.to) !== context.state.doc.toString()) return own;
  return { state: master, pos: range.from + context.pos, tree: ensureSyntaxTree(master, master.doc.length, 200) ?? syntaxTree(master) };
};

// The completion source of mentions, asking the component through
// `people`; `whole` says where the context is read (wholeAt).
const mentionSource = (people, whole) => {
  // "@login", and a space unless one follows already.
  const choose = (login) => (view, completion, from, to) => {
    const next = view.state.sliceDoc(to, to + 1);
    const text = `@${login}${next === " " || next === "\t" ? "" : " "}`;
    view.dispatch({ ...insertCompletionText(view.state, text, from, to), annotations: pickedCompletion.of(completion) });
  };
  return async (context) => {
    const typed = context.matchBefore(typedMention);
    if (typed === null) return null;
    if (wordBefore.test(context.state.sliceDoc(Math.max(0, typed.from - 2), typed.from))) return null;
    if (!mentionCounts(whole(context))) return null;
    const found = await unlessAborted(context, people.ask(typed.text.slice(1)));
    if (found === null || found.length === 0) return null;
    return {
      from: typed.from,
      // The server has chosen and ordered them: the library is not to
      // filter them again by the display name it shows.
      filter: false,
      options: found.map((person) => ({ label: person.name, detail: `@${person.login}`, apply: choose(person.login) })),
    };
  };
};

// The completion of emoji (WP5.86 of docs/PLAN.md). Two things open its
// list:
//
// - a colon that starts a word (at the start of a line, or after white
//   space), and the letters of a name after it; choosing an emoji writes
//   ":name:", the shortcode, which the page shows as the emoji. A colon
//   after a letter or a digit (10:30, "Note:") opens nothing, and a
//   character no name has (":)", ": ") closes the list.
// - "-:" at the start of a line, after any indentation, and the letters of
//   a name after it; choosing writes "- :name: ", an item of a bulleted
//   list that starts with the emoji, which the page shows in the bullet's
//   place. It is the editor's shorthand, not Markdown: "-:" left alone
//   stays as typed. It opens nothing on a table's line, or on one that may
//   become a table's delimiter row (-: | :-).
//
// The letters of a name are those of Wiki.Core.Markdown.Emoji's
// isEmojiNameChar: small letters, digits, "_", "+" and "-" (":+1:"). The
// names, and which of them match the letters, are Haskell's: the source
// asks the component, which answers with emojiMatches. Neither opens in
// code, math, a link or HTML, where a mention does not count either.
//
// Enter chooses an emoji only once two letters of a name are typed, or
// once the reader moved in the list with the arrows or Page Up and Page
// Down (to any entry, the first too): a colon, or a smiley such as
// ":p", at the end of a line, then Enter, is a new line. Tab and a click
// choose at once. Escape closes the list and writes a backslash before its
// colon ("\:", "-\:"), as one step of the undo: the colon is then text,
// and the list does not open there again.
const emojiChars = "[a-z0-9_+-]";
const typedEmoji = new RegExp(`:${emojiChars}*$`);
const typedBullet = new RegExp(`^([ \\t]*)-:(${emojiChars}*)$`);
const enterAfter = 2;

// Whether "-:" on this line may be a table's: the line before it or the
// rest of this one has a "|", or the tree has a table here.
const nearTable = (at) => {
  const { state, pos, tree } = at;
  const line = state.doc.lineAt(pos);
  if (state.sliceDoc(pos, line.to).includes("|")) return true;
  if (line.number > 1 && state.doc.line(line.number - 1).text.includes("|")) return true;
  for (let node = tree.resolveInner(pos, -1); node; node = node.parent) {
    if (node.name === "Table") return true;
    if (node.type.isTop) break;
  }
  return false;
};

// What the emoji's list completes before `pos`, or null: where it starts
// (the colon, or the "-" of "-:"), the letters typed of the name, and
// whether it is the "-:" of a bullet. Whether "-:" is near a table is
// asked where `at` says (wholeAt).
const emojiTyped = (state, pos, at = { state, pos, tree: syntaxTree(state) }) => {
  const line = state.doc.lineAt(pos);
  const before = state.sliceDoc(line.from, pos);
  const bullet = typedBullet.exec(before);
  if (bullet !== null) {
    return nearTable(at) ? null : { from: line.from + bullet[1].length, letters: bullet[2], bullet: true };
  }
  const colon = typedEmoji.exec(before);
  if (colon === null || (colon.index > 0 && !/\s/.test(before[colon.index - 1]))) return null;
  return { from: line.from + colon.index, letters: colon[0].slice(1), bullet: false };
};

// The completion source of emoji, asking the component through `names`;
// `whole` says where the context is read (wholeAt).
const emojiSource = (names, whole) => {
  // ":name:", or for "-:" the item "- :name: ", with no second space where
  // one follows already.
  const choose = (name, bullet) => (view, completion, from, to) => {
    const next = view.state.sliceDoc(to, to + 1);
    const text = bullet ? `- :${name}:${next === " " || next === "\t" ? "" : " "}` : `:${name}:`;
    view.dispatch({ ...insertCompletionText(view.state, text, from, to), annotations: pickedCompletion.of(completion) });
  };
  // Escape escapes the colon (see above): a backslash before it.
  const escapeColon = (state, head, view) => {
    const typed = emojiTyped(state, head, whole({ state, pos: head, view }));
    return typed === null ? null : { from: typed.bullet ? typed.from + 1 : typed.from, insert: "\\" };
  };
  return async (context) => {
    const at = whole(context);
    const typed = emojiTyped(context.state, context.pos, at);
    if (typed === null || !mentionCounts(at)) return null;
    const found = await unlessAborted(context, names.ask(typed.letters));
    if (found === null || found.length === 0) return null;
    return {
      from: typed.from,
      // Haskell has chosen and ordered them.
      filter: false,
      options: found.map(({ name, emoji }) => ({
        label: `:${name}:`,
        emoji,
        apply: choose(name, typed.bullet),
        enter: { after: enterAfter },
        // The letters as they are now, the table read where wholeAt says
        // (the master's text, for a row of the slide mode).
        typed: (state, head, view) => emojiTyped(state, head, whole({ state, pos: head, view })),
        escape: escapeColon,
      })),
    };
  };
};

// The completion of the wiki's own Markdown (WP5.124 (b) and (c) of
// docs/PLAN.md): the markers of its blocks after [[! and [[/ at a line's
// start, the kinds of box after [! on a quotation's first line, and the
// pages of the space after [[ anywhere a wiki link is read. What
// opens a list, what it offers and what each entry writes are Haskell's
// (Wiki.Core.Markdown.Complete): this asks the component through
// `markup` with the cursor's place, and shows the answer. The place is
// the cursor's line in the whole text (wholeAt: the master's, for a row of
// the slide mode), the line before the cursor and after it, and the names
// of the syntax tree's nodes at the cursor, innermost first, which say
// whether the cursor is in code, HTML, math or a link's address.
//
// markupGate is what may open a list, loosely: a source is asked after
// every key typed, and only a line that ends so asks the component, which
// asks the wiki's parser. It lets through more than the parser reads,
// never less: after [[, anything but a "]" (which ends a wiki link's text
// for the parser) or a "|" (after which the cursor is in a label, where
// no list opens). A "[" may stand in a link's address.
//
// A "/" at the line's start or after a space or a tab, and letters after
// it, asks too: the "/" menu of what the toolbar writes (WP5.124 (d)); and
// a backslash and letters: a command in math (WP5.124 (e)), where Haskell
// asks the parser whether it is in math.
const markupGate = /(\[\[[!/]|\[!)[A-Za-z-]*$|\[\[[^\]|]*$|(^|[ \t])\/[A-Za-z]*$|\\[A-Za-z]+$/;

// elsewhereGate is whether the line before the cursor may open the group
// "In other spaces" of the list after [[ (elsewhereSource): its last [[
// comes after its last ]], or it has a [[ and no ]], so that prose typed
// after a link closed on the line asks nothing. It compares the places
// of the two, each found once from the end, so it is linear in the line:
// a regular expression that looks for a ]] after each [[ is quadratic,
// and runs at every pause of the typing. A ]] cannot start inside a [[,
// so overlaps need no care: [[[ asks, and [[a]]] does not. Haskell
// decides the rest with the parser: the letters after the last [[, if a
// link to a page opens a list there (Wiki.App.Editor.Complete's
// linkLetters), and whether they are few or many enough to look up
// (Wiki.App.Editor.Elsewhere.Machine). Where nothing is looked up, the
// component replies with nothing at once, with no pause.
const elsewhereGate = (before) => before.lastIndexOf("[[") > before.lastIndexOf("]]");

// The "/" whose menu Escape closed, by position in each state, kept
// where the text around them moves: the letters typed after such a "/"
// do not open its menu again (as the emoji's Escape escapes its colon),
// until the "/" is typed anew. A "/" deleted is forgotten.
const dismissSlash = StateEffect.define();
const dismissedSlashes = StateField.define({
  create: () => [],
  update: (positions, tr) => {
    const kept = [];
    for (const at of positions) {
      const from = tr.changes.mapPos(at, 1);
      const to = tr.changes.mapPos(at + 1, -1);
      if (to - from === 1 && tr.newDoc.sliceString(from, to) === "/") kept.push(from);
    }
    for (const effect of tr.effects) if (effect.is(dismissSlash)) kept.push(effect.value);
    return kept;
  },
});

// The smallest change that turns a text into another, as {from, to,
// insert} (UTF-16 units of the old text): the two texts' common start
// and end are left alone, never between the halves of a surrogate pair.
// The toolbar's commands write through it (the editor's write, which
// wiki-app/jsbits/editor.js's wiki_editor_write calls), and so does the
// completion, so that text that does not change keeps what is on it: an
// assistant's undecided change, a fold, a problem's mark.
export const smallestChange = (old, text) => {
  let prefix = 0;
  const shorter = Math.min(old.length, text.length);
  while (prefix < shorter && old.charCodeAt(prefix) === text.charCodeAt(prefix)) prefix++;
  let suffix = 0;
  while (suffix < shorter - prefix && old.charCodeAt(old.length - 1 - suffix) === text.charCodeAt(text.length - 1 - suffix)) suffix++;
  const low = (string, at) => at > 0 && at < string.length && (string.charCodeAt(at) & 0xfc00) === 0xdc00;
  if (low(old, prefix) || low(text, prefix)) prefix--;
  if (low(old, old.length - suffix) || low(text, text.length - suffix)) suffix--;
  return { from: prefix, to: old.length - suffix, insert: text.slice(prefix, text.length - suffix) };
};

// The walk through the places of a command the "/" menu wrote (#301): a
// link's text and then its address, a table's cells, and so on; and through
// the braces of a command of math chosen after a backslash (\frac{}{}), one
// pair or more. Tab goes
// to the next place and Shift+Tab to the one before; Tab on the last
// place puts the cursor where the writing goes on and ends the walk.
//
// The places are the library's snippet fields (@codemirror/autocomplete):
// it keeps them through edits, marks them, binds Tab, Shift+Tab and
// Escape (snippetKeys, in completions below), moves to a field clicked,
// and ends the walk when the selection leaves the field it is in, or an
// edit deletes across a field's edge. The library makes fields only
// through `snippet`, which also writes a template's text: an indentation
// before each further line, and a line break at a "\r". The menu writes
// the command's text itself (writeOption), so the template is a stand-in
// of one line with the text's length and the places where they are, and
// only the fields of that snippet's transaction are taken.
//
// Two of the library's parts are taken once, here, through its own
// functions on a scratch state: the extension that holds the fields (its
// state, keys, clicks and marks), which it otherwise adds to an editor
// the first time a snippet is written; and clearSnippet's effect, which
// ends the fields. Null where the library does not give them as expected:
// then no command has a walk, and each is written as before, its first
// place selected.
const snippetParts = (() => {
  let started = null;
  snippet("${1}x${0}")({ state: EditorState.create(), dispatch: (tr) => (started = tr) }, null, 0, 0);
  const extension = started?.effects.find((effect) => effect.is(StateEffect.appendConfig))?.value ?? null;
  let end = null;
  if (started !== null) clearSnippet({ state: started.state, dispatch: (tr) => (end = tr.effects.length === 1 ? tr.effects[0] : null) });
  return extension !== null && end !== null ? { extension, end } : null;
})();

// The range of the text a walk's command wrote, {from, to} in UTF-16
// units of the view's text, while its walk lasts: set by the command's
// write (startWalk), mapped through each change, and cleared (endWalk)
// where the extender below ends the walk, and when a snippet of another
// kind is written. The library says whether a walk lasts
// (hasNextSnippetField: its fields end as the last is reached), so the
// range counts only while it does (walkOf).
const startWalk = StateEffect.define({
  map: (range, mapping) => ({ from: mapping.mapPos(range.from, -1), to: mapping.mapPos(range.to, 1) }),
});
const endWalk = StateEffect.define();
const walkRange = StateField.define({
  create: () => null,
  update: (range, tr) => {
    for (const effect of tr.effects) {
      if (effect.is(startWalk)) return effect.value;
      if (effect.is(endWalk)) return null;
    }
    return range !== null && tr.docChanged ? { from: tr.changes.mapPos(range.from, -1), to: tr.changes.mapPos(range.to, 1) } : range;
  },
});

// The range of the walk a state is in, or null.
const walkOf = (state) => (hasNextSnippetField(state) ? (state.field(walkRange, false) ?? null) : null);

// Whether a transaction is the reader's own typing in this view: keys,
// a paste, a drop, a deletion, a completion chosen, Enter. Not an undo or
// a redo, the toolbar's or the assistant's write (input.wiki), a
// replacement of the search, a slide moved, deleted or added, nor a
// change a row of the slide mode takes from the master (mirrored) or the
// master from a row (rowOf).
const typingEvents = ["input.type", "input.paste", "input.drop", "input.complete", "input.escape", "delete.backward", "delete.forward", "delete.selection", "delete.cut", "delete.line"];
const ownTyping = (tr) =>
  !tr.annotation(mirrored) && tr.annotation(rowOf) === undefined && (["input", "delete"].includes(tr.annotation(Transaction.userEvent)) || typingEvents.some((event) => tr.isUserEvent(event)));

// A change that is not the reader's typing and touches the text the
// walk's command wrote (an undo of the command, the assistant's edit in a
// place, the master's change in a row) ends the walk, in the same
// transaction: the library would keep its fields, mapped, wherever the
// selection is not moved out of them.
const walkEnds = EditorState.transactionExtender.of((tr) => {
  if (!tr.docChanged || ownTyping(tr)) return null;
  const range = walkOf(tr.startState);
  if (range === null || !tr.changes.touchesRange(range.from, range.to)) return null;
  return { effects: [snippetParts.end, endWalk.of(null)] };
});

// The effects that start a walk through an entry's places, written as
// `changes` (a ChangeSet of the state) with the entry's text starting at
// `at`: the library's fields, from a stand-in template, and the range of
// the command's text (the changes, and the places up to where the writing
// goes on). None for an entry without places, or with places that are not
// in its text, in order and apart.
const walkStart = (state, changes, at, option) => {
  if (snippetParts === null || !Array.isArray(option.places) || option.places.length < 1 || !Number.isInteger(option.after)) return [];
  const places = option.places.map(([from, to]) => [unitsOf(option.insert, from), unitsOf(option.insert, to)]);
  const after = unitsOf(option.insert, option.after);
  const apart = places.every(([from, to], i) => from <= to && (i === 0 ? from >= 0 : from > places[i - 1][1]));
  if (!apart || after <= places[places.length - 1][1] || after > option.insert.length) return [];
  const filler = (n) => "x".repeat(n);
  let template = "";
  let pos = 0;
  places.forEach(([from, to], i) => {
    template += filler(from - pos) + (to > from ? `\${${i + 1}:${filler(to - from)}}` : `\${${i + 1}}`);
    pos = to;
  });
  template += `${filler(after - pos)}\${0}`;
  let fields = [];
  const scratch = EditorState.create({ doc: state.doc, extensions: snippetParts.extension });
  snippet(template)({ state: scratch, dispatch: (tr) => (fields = tr.effects) }, null, at, at);
  let from = at + places[0][0];
  let to = at + after;
  changes.iterChangedRanges((_fromA, _toA, fromB, toB) => {
    from = Math.min(from, fromB);
    to = Math.max(to, toB);
  });
  return [...fields, startWalk.of({ from, to })];
};

// An option's text written in place of from..to of a view's text, as the
// smallest change ('smallestChange'), selecting start..end (UTF-16 units
// of the text written, from `from`), one step of the undo.
const writeText = (view, completion, from, to, text, start, end) => {
  const change = smallestChange(view.state.sliceDoc(from, to), text);
  view.dispatch({
    changes: { from: from + change.from, to: from + change.to, insert: change.insert },
    selection: EditorSelection.single(from + start, from + end),
    scrollIntoView: true,
    annotations: [pickedCompletion.of(completion), Transaction.userEvent.of("input.complete"), isolateHistory.of("full")],
  });
};

// Whether a view's text is still, outside the range an entry replaces
// (from..to, and on to the cursor), the text an answer was made from
// outside its range (asked: {text, from, to}, in the master's text for a
// row of the slide mode).
const unchangedSince = (host, view, asked, from, to) => {
  const { state, pos } = wholeAt(host, { state: view.state, pos: from, view });
  const end = pos + Math.max(to, view.state.selection.main.head) - from;
  return state.doc.sliceString(0, pos) === asked.text.sliceString(0, asked.from) && state.doc.sliceString(end) === asked.text.sliceString(asked.to);
};

// The effect that keeps the "/" before the cursor's letters from opening
// its menu again, or null where no "/" is there.
const dismissAt = (state) => {
  const head = state.selection.main.head;
  let at = head;
  while (at > 0 && /[A-Za-z]/.test(state.sliceDoc(at - 1, at))) at--;
  return state.sliceDoc(at - 1, at) === "/" ? dismissSlash.of(at - 1) : null;
};

// What an option of the wiki's own Markdown writes when it is chosen, in
// a view: its snippet, or its text as it is (insert), in place of the
// range the list was for; or, for one given the cursor's whole line (an
// entry of the "/" menu, a command of math with its braces), its text in
// place of that line, with its selection and, for a command with several
// places (or a command of math's one pair of braces), a walk through them
// (walkStart), if the line still reads as the one the answer was made for
// (a list kept from before the last key writes nothing); then, for an
// entry that opens a dialog, a "wiki-complete-action" event on the host,
// which the component answers.
const writeOption = (host, option, asked) => (view, completion, from, to) => {
  // Decided in the step that writes: the answer was made from the text it
  // read (for a row of the slide mode, the master's: wholeAt), all of it,
  // not the cursor's line alone (an assistant's change below the line,
  // made while the list was open, changes what a block needs around it).
  // Where the text outside what the entry replaces (and the letters typed
  // since, up to the cursor) is not that text any more, nothing is written
  // and the list closes; the next letter is answered afresh.
  if (!unchangedSince(host, view, asked, from, to)) {
    closeCompletion(view);
    return;
  }
  if (option.line === undefined && option.insert !== undefined) {
    // No place to fill: the text as it is, the cursor after it.
    writeText(view, completion, from, to, option.insert, option.insert.length, option.insert.length);
  } else if (option.line === undefined) {
    snippet(option.template)(view, completion, from, to);
    // As the toolbar's writes, a step of the undo of its own: what is typed
    // next (over a place to fill) is not joined to it. The fields are this
    // snippet's now, not a walk's of the "/" menu (walkRange).
    view.dispatch({ annotations: isolateHistory.of("after"), effects: endWalk.of(null) });
  } else {
    const line = view.state.doc.lineAt(from);
    if (line.text !== option.line) return;
    const [start, end] = option.select.map((n) => unitsOf(option.insert, n));
    // Two changes in one transaction: the / and its letters taken away,
    // and the command's edit, the smallest change between the line
    // without them and the text written, its ends moved past them. So
    // the text the two leave alone between them is not written again (an
    // assistant's undecided change on it stays). An edit that would run
    // across them (none of the toolbar's, at an empty selection) is one
    // change.
    const [queryFrom, queryTo] = option.query.map((n) => unitsOf(option.line, n));
    const size = queryTo - queryFrom;
    const edit = smallestChange(option.line.slice(0, queryFrom) + option.line.slice(queryTo), option.insert);
    const changes = view.state.changes(
      edit.from < queryFrom && edit.to > queryFrom
        ? [{ from: line.from + edit.from, to: line.from + edit.to + size, insert: edit.insert }]
        : [
            { from: line.from + queryFrom, to: line.from + queryTo, insert: "" },
            {
              from: line.from + (edit.from < queryFrom || (edit.from === queryFrom && edit.to === queryFrom) ? edit.from : edit.from + size),
              to: line.from + (edit.to <= queryFrom ? edit.to : edit.to + size),
              insert: edit.insert,
            },
          ],
    );
    view.dispatch({
      changes,
      selection: EditorSelection.single(line.from + start, line.from + end),
      scrollIntoView: true,
      annotations: [pickedCompletion.of(completion), Transaction.userEvent.of("input.complete"), isolateHistory.of("full")],
      // A command with several places, or braces in math: Tab goes
      // through them (walkStart).
      effects: walkStart(view.state, changes, line.from, option),
    });
  }
  if (option.action !== undefined) host.dispatchEvent(new CustomEvent("wiki-complete-action", { detail: option.action }));
};

// The answer is {from, through, options, enter, escape}: where the text
// an entry replaces starts in the line, and how many characters after the
// cursor it replaces too (the end of a link typed already, on this line
// or a line below), in characters; each option's label, its snippet (@codemirror/autocomplete's,
// whose first place to fill the cursor goes to, and Tab to the next) or
// the text it writes as it is (insert), and
// what is shown grey beside it as the option's detail (where a page is,
// and where a plugin's entry comes from); and what Enter and Escape do,
// for every option of the list. An option may also say what it writes in
// place of the cursor's whole line, with the places to go through with
// Tab (places, after), and what the editor does then (writeOption).
const markupSource = (host, markup, whole) => async (context) => {
  const place = placeOf(context, whole);
  if (!markupGate.test(place.before)) return null;
  const found = await unlessAborted(context, markup.ask(JSON.stringify(place.detail), place.detail));
  return listOf(host, context, place, found);
};

// Where a source of the wiki's own Markdown is asked: the cursor's line in
// the whole text (wholeAt), the line before the cursor and after it, and
// the question's detail, {line, before, after, nodes}.
const placeOf = (context, whole) => {
  const { state, pos, tree } = whole(context);
  const line = state.doc.lineAt(pos);
  const before = state.sliceDoc(line.from, pos);
  const after = state.sliceDoc(pos, line.to);
  const nodes = [];
  for (let node = tree.resolveInner(pos, -1); node; node = node.parent) nodes.push(node.name);
  return { state, pos, before, detail: { line: line.number, before, after, nodes: nodes.join(" ") } };
};

// The list of an answer, for the library, or null for none; its options
// in a section of the list when one is given (elsewhereSource), after
// every option that has none.
const listOf = (host, context, place, found, section) => {
  const { state, pos, before } = place;
  if (found === null || found.options.length === 0) return null;
  // The line's text before the cursor is the same in a row and in the
  // master, so the replaced text's length in units is read from it.
  const from = context.pos - (before.length - unitsOf(before, found.from));
  if (found.escape === "dismisses" && context.state.field(dismissedSlashes, false)?.includes(from)) return null;
  // What the entry replaces after the cursor may run over lines below (a
  // link that ends there): its length in units is read from the text
  // after the cursor, two units at most for each character.
  const following = state.sliceDoc(pos, Math.min(state.doc.length, pos + 2 * found.through));
  // The text the answer was made from, and the range an entry replaces in
  // it, for the check that it is still that text when an entry is chosen.
  const asked = { text: state.doc, from: pos - (context.pos - from), to: pos + unitsOf(following, found.through) };
  return {
    from,
    to: context.pos + unitsOf(following, found.through),
    // Haskell has chosen and ordered them.
    filter: false,
    options: found.options.map((option) => ({
      label: option.label,
      detail: option.detail,
      section,
      apply: writeOption(host, option, asked),
      enter: found.enter,
      typed: (s, head) => ({ from, letters: s.sliceDoc(from, head) }),
      // The "/" as the text is when Escape is pressed: the letters before
      // the cursor and the "/" before them, wherever a change before it
      // has moved it since the answer.
      dismiss: found.escape === "dismisses" ? dismissAt : undefined,
    })),
  };
};

// The pages of other spaces after [[ (#301): a group of the list of its
// own, "In other spaces", below the space's own pages (markupSource),
// which come first and stay as they are. The component looks them up on
// the server once the typing pauses, so the answer comes later than the
// space's own: the library shows the list it has meanwhile, and adds the
// group when the answer comes. Its options say what Enter and Escape do
// as the space's own do, so that the keys act the same when the space's
// own list is empty and only this group is shown.
//
// It asks through `elsewhere`, an asker of its own that keeps no answer:
// an answer kept would outlive a change of the reader. A question is
// given up when the text changes (abort on a change of the document), so
// that a late answer writes nothing and opens nothing. When a question is
// given up is decided in one place (elsewhereGiveUp, and the asker's stop
// when the editor goes), and the asker's giveUp tells the component of
// each, so that it never looks up letters CodeMirror no longer asks
// about. A line with no unfinished [[ before the cursor returns null at
// once, so that no other list waits for this source. The gate reads the
// view's own line, which a row shares with the master, before anything
// else: the place in the whole text (placeOf) parses a row's master to
// its end, which is not needed for a line that asks nothing.
//
// An answer with no page is an empty result from just after the [[, not
// null: the library takes null for "nothing here" and asks such a source
// again only for a letter typed, while a result, even empty, is asked
// again when a letter of it is deleted. So "onbx", which finds nothing,
// asks again for "onb" once the x is deleted. Escape still closes it, as
// it closes every source.
const elsewhereSection = { name: "In other spaces", rank: 1 };
const elsewhereSource = (host, elsewhere, whole) => (context) => {
  const line = context.state.doc.lineAt(context.pos);
  const before = context.state.sliceDoc(line.from, context.pos);
  if (!elsewhereGate(before)) return null;
  const place = placeOf(context, whole);
  const asked = new Promise((resolve) => {
    elsewhere.ask(JSON.stringify(place.detail), place.detail, context.view).then(resolve);
    context.addEventListener("abort", () => resolve(null), { onDocChange: true });
  });
  const none = { from: line.from + before.lastIndexOf("[[") + 2, options: [] };
  return asked.then((found) => (context.aborted ? null : (listOf(host, context, place, found, elsewhereSection) ?? none)));
};

// An entry of the emoji's list shows its emoji before its name; a
// mention's shows nothing more.
const emojiOfOption = {
  position: 30,
  render: (completion) => {
    if (completion.emoji === undefined) return null;
    const shown = document.createElement("span");
    shown.className = "cm-completionEmoji";
    shown.setAttribute("aria-hidden", "true");
    shown.textContent = completion.emoji;
    return shown;
  },
};

// The completion of one editor, of mentions, of emoji and of the wiki's
// own Markdown, in one of the library's completions (two would fight over
// the keys and the list), and
// how the component answers it. The master and the rows of the slide mode
// share it (attachRow); slide by slide, the master's asks nothing and never
// starts (masterCompletion, quiet), so that a row's typing, which reaches
// the master as typing, starts no query of the master's: not even one that
// would be "pending" until its sources answered nothing.

// The master's completion: quiet while the presentation is edited slide by
// slide, and the whole one for the raw Markdown.
const masterCompletion = new Compartment();

// How long a list is shown before the library takes its keys (its own
// default): a key pressed as the list appears is the typing's.
const interactionDelay = 75;

const completions = (host) => {
  const whole = (context) => wholeAt(host, context);
  const people = asker(host, "wiki-mention");
  const names = asker(host, "wiki-emoji");
  const markup = asker(host, "wiki-complete", false);
  const elsewhere = asker(host, "wiki-complete-elsewhere", false);
  // What Enter and Escape do in the list shown is what its options say
  // (its first, since every option of a list says the same): `enter` is
  // "chooses" (or nothing), to choose at once, or {after: n}, to choose
  // only once n letters are typed (`typed`, the letters as they are now,
  // {from, letters}, given the state, the cursor and the view, whose
  // whole text wholeAt reads) or the reader moved in the list; `escape` is nothing,
  // to close the list, or what to write as it closes; `dismiss` is
  // nothing, or the effect that keeps the list's "/" from opening it again
  // (dismissedSlashes). A mention's list chooses at once and closes; the
  // emoji's chooses after two letters and escapes its colon; the wiki's
  // own Markdown says in its answer, its "/" menu dismissing its "/".
  // A list is shown while a source is still asked for, too: the space's
  // pages after [[ are shown while the pages of other spaces are looked up
  // (elsewhereSource), and its keys are the list's. A list the library
  // shows greyed out while it asks again after a key is no list here
  // (currentCompletions gives none).
  const shown = (state) => currentCompletions(state)[0] ?? null;
  // Whether the reader moved in a list that waits for letters with the keys (an arrow,
  // Page Up or Page Down) since it was shown for the letters typed: what
  // was typed then ({from, letters}), by view. A move counts whichever
  // entry it lands on, the first too (ArrowDown in a list of one, or down
  // and back up). It is forgotten when the view's list closes, and does
  // not count once other letters are typed. The extension is shared by
  // the master and the rows of the slide mode (attachRow), and each has a
  // list of its own: the hidden master's transactions (the check's
  // problems after a pause) must not forget a row's move.
  const moved = new WeakMap();
  const moving = (binding) => ({
    ...binding,
    run: (view) => {
      const done = binding.run(view);
      const option = shown(view.state);
      if (done && option?.enter?.after !== undefined) moved.set(view, option.typed(view.state, view.state.selection.main.head, view));
      return done;
    },
  });
  // When each view's list was shown, while it is: the library takes the
  // list's keys only once it has been shown for interactionDelay, which
  // the browser tests wait for (ready, below) before they press one.
  const shownAt = new WeakMap();
  // The browser tests' waits for a view's completion to be answered
  // (answered, below), by view: each resolved by the update that ends the
  // view's "pending". The library asks its sources a moment after the last
  // key (its activateOnTypingDelay), on a timer the program does not know
  // of, so a test cannot wait for the answer by waiting for the program.
  const answering = new WeakMap();
  // Where every question about the pages of other spaces that ends with
  // no answer passes: a view's questions still out are given up
  // (abandonFrom) when its text changes (more typed, the line deleted: the
  // library asks anew, if at all), when its completion is no longer asked
  // for (Escape with or without a list, the component's own close, an
  // entry chosen), when the text loses the focus (a click on another
  // control), and when the view goes (a row closed, the editor gone). An
  // answer that came is not out any more, so the update that shows it
  // gives nothing up.
  //
  // On the loss of the focus the completion is closed too: the library
  // closes a list shown then, but not a completion still asked for with
  // no list, whose late answer would open one in a text without the
  // focus. The focus moved into the list itself closes nothing, as the
  // library's own rule. This is done in the blur event, outside an update
  // of the view, where a transaction may be dispatched.
  const elsewhereGiveUp = ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.view = view;
      }
      update(update) {
        if (update.docChanged || completionStatus(update.state) !== "pending") elsewhere.abandonFrom(update.view);
      }
      destroy() {
        elsewhere.abandonFrom(this.view);
      }
    },
    {
      eventHandlers: {
        blur(event) {
          if (event.relatedTarget?.closest?.(".cm-tooltip-autocomplete")) return;
          elsewhere.abandonFrom(this.view);
          if (completionStatus(this.view.state) !== null) closeCompletion(this.view);
        },
      },
    },
  );
  const forgetMoves = EditorView.updateListener.of((update) => {
    const status = completionStatus(update.state);
    const active = shown(update.state) !== null;
    if (moved.has(update.view) && !active) moved.delete(update.view);
    if (!active) shownAt.delete(update.view);
    else if (!shownAt.has(update.view)) shownAt.set(update.view, Date.now());
    if (status !== "pending" && answering.has(update.view)) {
      const waits = answering.get(update.view);
      answering.delete(update.view);
      for (const resolve of waits) resolve();
    }
  });
  // A promise of the moment a view's completion is no longer being asked
  // for: its sources have answered, and the list is shown or not.
  const answered = (view) => {
    if (completionStatus(view.state) !== "pending") return Promise.resolve();
    return new Promise((resolve) => answering.set(view, [...(answering.get(view) ?? []), resolve]));
  };
  // Enter chooses as the list says; when it chooses nothing, it is the
  // editor's Enter (markupEnter): a new line, or the next item of a list.
  const enter = (view) => {
    const option = shown(view.state);
    if (option?.enter?.after === undefined) return acceptCompletion(view);
    const typed = option.typed(view.state, view.state.selection.main.head, view);
    if (typed === null) return false;
    const move = moved.get(view);
    const chosen = move !== undefined && move !== null && move.from === typed.from && move.letters === typed.letters;
    if (typed.letters.length < option.enter.after && !chosen) return false;
    return acceptCompletion(view);
  };
  // Escape acts only on a list that is shown: the library's closes a
  // completion still being asked for too, which would keep Escape from the
  // form while nothing is shown. It closes the list, and writes what the
  // list says, as one step of the undo.
  // A completion still asked for with no list shown (the pages of other
  // spaces after [[, looked up while the space's own list is empty) is
  // given up, and the key goes on: its answer, coming after Escape, opens
  // no list.
  const escape = (view) => {
    const option = shown(view.state);
    if (option === null) {
      if (completionStatus(view.state) === "pending") closeCompletion(view);
      return false;
    }
    const written = option.escape?.(view.state, view.state.selection.main.head, view) ?? null;
    closeCompletion(view);
    if (written !== null) {
      view.dispatch({ changes: written, annotations: isolateHistory.of("full"), userEvent: "input.escape" });
    }
    const dismissal = option.dismiss?.(view.state) ?? null;
    if (dismissal !== null) view.dispatch({ effects: dismissal });
    return true;
  };
  // The list's keys: the library's, Enter and Escape as above, and Tab,
  // which chooses at once. A key the list acts on goes no further, so that
  // the form's keydown (wiki-app/jsbits/editor.js) does not act on it too:
  // Tab does not indent and Escape does not close a menu. A key the list
  // does not act on goes on as before.
  const own = new Set(["Enter", "Escape"]);
  const moves = new Set(["ArrowDown", "ArrowUp", "PageDown", "PageUp"]);
  const keys = [
    ...completionKeymap.filter((binding) => !own.has(binding.key)).map((binding) => (moves.has(binding.key) ? moving(binding) : binding)),
    { key: "Enter", run: enter },
    { key: "Escape", run: escape },
    { key: "Tab", run: acceptCompletion },
  ];
  // updateSyncTime 0: the list a source has answered is shown at once,
  // while a slower source is still asked for (the pages of other spaces
  // after [[), rather than a tenth of a second later as the library's
  // default would (sources that answer at once are all in by then).
  const config = { icons: false, defaultKeymap: false, addToOptions: [emojiOfOption], interactionDelay, updateSyncTime: 0 };
  const ownKeys = Prec.highest(keymap.of(keys.map((binding) => ({ ...binding, stopPropagation: true }))));
  // The keys of a snippet being filled in (an entry of the wiki's own
  // Markdown chosen, a command of the "/" menu with several places, or a
  // command of math with its braces):
  // Tab and Shift+Tab to its next and previous place, Escape to stop
  // filling it in, as the library binds them, but going no further when
  // they act, so that the form's keydown does not also indent with Tab or
  // close a menu with Escape. (CodeMirror joins the bindings of a key at
  // one precedence, and stops the key when any of them says so: the
  // list's Tab and Escape above say so too.) Shift+Tab on the first place
  // of a "/" command's walk stays there, so that it neither leaves the
  // editor nor goes on to the form.
  const snippetKeys = snippetKeymap.of([
    { key: "Tab", run: nextSnippetField, shift: (view) => prevSnippetField(view) || walkOf(view.state) !== null, stopPropagation: true },
    { key: "Escape", run: clearSnippet, stopPropagation: true },
  ]);
  // The library's fields, in place from the start (snippetParts), after
  // the list's keys, as the library would add them, so that the list's
  // Tab comes first; and the "/" menu's walks over them.
  const fields = snippetParts === null ? [] : [snippetParts.extension, walkRange, walkEnds];
  return {
    extension: [
      autocompletion({
        ...config,
        override: [mentionSource(people, whole), emojiSource(names, whole), markupSource(host, markup, whole), elsewhereSource(host, elsewhere, whole)],
      }),
      dismissedSlashes,
      forgetMoves,
      elsewhereGiveUp,
      ownKeys,
      snippetKeys,
      fields,
    ],
    // The same, asking nothing and never starting on typing: the master's
    // slide by slide (masterCompletion). The library's state stays, so that
    // a query or a timer of its from before goes on finding it.
    quiet: [autocompletion({ ...config, override: [], activateOnTyping: false }), dismissedSlashes, forgetMoves, ownKeys, snippetKeys, fields],
    mentioned: people.answer,
    emojied: names.answer,
    completed: markup.answer,
    completedElsewhere: elsewhere.answer,
    status: (state) => completionStatus(state) ?? "",
    // Whether a view's list is shown and takes its keys now.
    ready: (view) => shownAt.has(view) && Date.now() - shownAt.get(view) >= interactionDelay,
    // For the browser tests: a promise of the moment a view's completion
    // has its answer, and one of the moment the list then shown takes its
    // keys (true), or of the answer when it shows no list (false). The
    // library takes the keys interactionDelay after the list is shown, by
    // the clock, and says so by no event: the second waits out what is
    // left of that time.
    answered,
    takesKeys: (view) =>
      answered(view).then(
        () =>
          new Promise((resolve) => {
            const check = () => {
              if (!shownAt.has(view)) return resolve(false);
              const left = interactionDelay - (Date.now() - shownAt.get(view));
              if (left <= 0) resolve(true);
              else setTimeout(check, left);
            };
            check();
          }),
      ),
    stop: () => {
      people.stop();
      names.stop();
      markup.stop();
      elsewhere.stop();
    },
  };
};

// CodeMirror's standard keys, but for the Emacs keys a Mac has that are
// the toolbar's shortcuts there too: Ctrl+B, Ctrl+E and Ctrl+K are bold,
// code and link (wiki-app/jsbits/editor.js, which takes Ctrl or Cmd), not
// a move left, to the line's end, or a deletion to it; and but for
// Escape, which CodeMirror spends on making a selection a cursor: Escape
// is the editor's, which closes its menu or its search
// (Wiki.App.View.Editor's keys), and a completion's list, open, takes it
// first (completions, above).
const toolbarKeys = new Set(["Ctrl-b", "Ctrl-e", "Ctrl-k"]);
const textKeys = standardKeymap.filter((binding) => !toolbarKeys.has(binding.mac) && binding.key !== "Escape");

// Enter in a list or a quotation (WP5.124 (a) of docs/PLAN.md, #187). What
// Enter writes is decided in Haskell (Wiki.Core.Markdown.Enter's edit,
// with the wiki's own parser): a line break alone, a line break and the
// start of the next item or quoted line, an item split in two at the
// cursor, or the cursor's line replaced, an empty item or quoted line
// gone up a level; and after a new item of a numbered list, the numbers
// of the items after it. This asks it and makes the answer one
// transaction, one step of the undo. A selection, several
// cursors, a host without the callback, an ask that throws or comes back
// unanswered are a line break and nothing more: Enter never does
// nothing.

// Where the wiki's parser starts a top-level block with nothing open
// above it, in the text the component last checked
// (Wiki.Core.Markdown.Starts, given by Wiki.App.Editor.Browser's
// offerStarts): {starts, firstChange}, the starts as offsets mapped through
// the changes since, and where the first of those changes is. The text
// before firstChange is the text checked, so a start whose line ends at
// or before it is still one. Until the first check, only the start of the
// text, which is always one. CodeMirror's own tree cannot say
// where such a start is: it knows no footnote's definition, none of the
// wiki's own blocks, and reads HTML in a page otherwise.
const setEnterStarts = StateEffect.define();
const enterStarts = StateField.define({
  create: () => ({ starts: [0], firstChange: 0 }),
  update: (value, tr) => {
    for (const effect of tr.effects) if (effect.is(setEnterStarts)) return effect.value;
    if (!tr.docChanged) return value;
    let { firstChange } = value;
    tr.changes.iterChangedRanges((fromA) => {
      firstChange = Math.min(firstChange, fromA);
    });
    return { starts: value.starts.map((start) => tr.changes.mapPos(start, 1)), firstChange };
  },
});

// What Enter does at a position of a state, asked of Haskell through the
// host's wikiEnter (Wiki.App.Editor.Browser's enterCallback): {change,
// renumbered, cursor, longer} (Wiki.Core.Markdown.Enter's Edit), each
// change [from, to, old, insert] with its range in UTF-16 units from the
// position, and the cursor's place after them the same way; null for a
// line break alone. The callback answers before it returns, on the object
// it is given. First where the text it reads starts and ends
// (Wiki.Core.Markdown.Starts' textRange): it is given the starts the last
// check kept, as mapped through the changes since, each with where its
// line now starts and ends, and answers "from to longer", or nothing past
// the limit. Then what Enter does, given that text before the position
// and after it, and whether it ends where the page does. Where the answer
// says that a numbered list may go on past that text (longer), it is
// asked once more with the text up to where a longer one ends, and the
// numbers of that answer are taken if its change on the cursor's line is
// the same.
const askEnter = (host, state, pos) => {
  const enter = host.wikiEnter;
  const kept = state.field(enterStarts, false);
  if (typeof enter !== "function" || kept === undefined) return null;
  const { doc } = state;
  const line = doc.lineAt(pos);
  // Each start, its line's start and end, and whether its line is flush
  // (Wiki.Core.Markdown.Starts' Kept): text from its first column.
  const starts = kept.starts.map((start) => {
    const at = doc.lineAt(start);
    return [start, at.from, at.to, /^[^ \t]/.test(at.text)];
  });
  const cut = { cut: JSON.stringify({ kept: starts, firstChange: kept.firstChange, lineStart: line.from, lineEnd: line.to, length: doc.length }), range: null };
  try {
    enter(cut);
    if (typeof cut.range !== "string") return null;
    const [from, to, longer] = cut.range.split(" ").map(Number);
    if (!(Number.isInteger(from) && Number.isInteger(to) && Number.isInteger(longer) && from <= pos && pos <= to && to <= longer && longer <= doc.length)) return null;
    const asked = (end) => {
      const ask = { cut: null, before: state.sliceDoc(from, pos), after: state.sliceDoc(pos, end), ends: end === doc.length, answer: null };
      enter(ask);
      return typeof ask.answer === "string" ? JSON.parse(ask.answer) : null;
    };
    const answer = asked(to);
    if (answer === null || !answer.longer) return answer;
    const again = longer > to ? asked(longer) : null;
    const same = again !== null && !again.longer && JSON.stringify(again.change) === JSON.stringify(answer.change) && again.cursor === answer.cursor;
    return same ? again : { ...answer, renumbered: [] };
  } catch {
    return null;
  }
};

// The transaction of an answer of askEnter at a cursor, or null where a
// change's range is not in the state or does not hold the text the answer
// says it holds: a wrong offset writes nothing.
const enterAnswered = (state, head, answer) => {
  const changes = [answer.change, ...(Array.isArray(answer.renumbered) ? answer.renumbered : [])].map((change) => {
    const [from, to, old, insert] = Array.isArray(change) ? change : [];
    return { from: head + from, to: head + to, old, insert };
  });
  const sound = (change) =>
    Number.isInteger(change.from) && Number.isInteger(change.to) && 0 <= change.from && change.from <= change.to && change.to <= state.doc.length && typeof change.insert === "string" && state.sliceDoc(change.from, change.to) === change.old;
  if (!changes.every(sound) || !Number.isInteger(answer.cursor)) return null;
  return {
    changes: changes.map(({ from, to, insert }) => ({ from, to, insert })),
    selection: EditorSelection.cursor(head + answer.cursor),
    scrollIntoView: true,
    userEvent: "input",
  };
};

// The editor's Enter in the master: askEnter's answer, or a line break.
// Shift+Enter is always a line break and nothing more. Both come after the
// completion's keys, so that Enter chooses from an open list first. A row
// of the slide mode has an Enter of its own (attachRow), which asks about
// the master's text.
const markupEnter = (host) => ({
  key: "Enter",
  run: (view) => {
    const { state } = view;
    const { main } = state.selection;
    const answer = state.selection.ranges.length === 1 && main.empty ? askEnter(host, state, main.head) : null;
    const transaction = answer === null ? null : enterAnswered(state, main.head, answer);
    if (transaction === null) return insertNewline(view);
    view.dispatch(transaction);
    return true;
  },
  shift: insertNewline,
});

// The editors attached, so that one whose host has left the page (the
// editor closed without its finalizer reaching it) is let go of: a view
// listens on the window, which would keep it alive.
const editors = new Set();

// The rows of a presentation's slide mode (WP5.103 of docs/PLAN.md). A row
// is a small CodeMirror over one range of the master: the CodeMirror that
// attach() puts in the editor's host, which holds the whole text, its one
// history, its problems and its completion. A row has no history of its
// own. Each transaction a row makes is sent on to the master at once, its
// changes and selection moved by the row's start, with its user event, so
// that the master's history groups typing in a row as it groups typing in
// the master. Each change of the master that a row did not make (an undo,
// a toolbar command, the assistant) is put into the rows it touches. Which
// text is which row is Haskell's (Wiki.Core.SlideRows): the master keeps
// the rows' layout it was given (rowsLayout) and maps it through each
// change; this only forwards and maps.
//
// Offsets cross to Haskell in characters (code points), and are UTF-16
// units here: unitsOfAll and charactersOfAll convert them, each way, in
// one pass over the text.
//
// `rowOf` marks a master transaction with the key of the row it came from,
// and `mirrored` marks a row transaction that only copies the master's,
// which is not sent back.
const rowOf = Annotation.define();
const mirrored = Annotation.define();

// The UTF-16 offsets of some offsets in characters into a text, and the
// other way, in the order given.
const unitsOfAll = (text, counts) => {
  const order = counts.map((count, index) => [count, index]).sort((a, b) => a[0] - b[0]);
  const found = new Array(counts.length);
  let at = 0;
  let n = 0;
  for (const [count, index] of order) {
    while (n < count && at < text.length) {
      at += text.codePointAt(at) > 0xffff ? 2 : 1;
      n++;
    }
    found[index] = at;
  }
  return found;
};

const charactersOfAll = (text, units) => {
  const order = units.map((unit, index) => [unit, index]).sort((a, b) => a[0] - b[0]);
  const found = new Array(units.length);
  let at = 0;
  let n = 0;
  for (const [unit, index] of order) {
    while (at < unit && at < text.length) {
      at += text.codePointAt(at) > 0xffff ? 2 : 1;
      n++;
    }
    found[index] = n;
  }
  return found;
};

// The rows' layout, in the master's state: each row's key and range,
// {key, from, to} in UTF-16 units, in the order of the text, as Haskell
// last set it (setLayout), mapped through every change since: a start
// stays before what is put in at it, and an end goes after it, so that
// text typed at either end of a row is the row's.
const setLayout = StateEffect.define();

// A layout mapped through a change, as rowsLayout maps it.
const mappedLayout = (rows, mapping) => rows.map((row) => ({ key: row.key, from: mapping.mapPos(row.from, -1), to: mapping.mapPos(row.to, 1) }));

// A structural step (a slide moved, deleted or added; the editor's step): the
// layout before the step's change and the layout after it, keys included.
// The step's transaction carries it, and its inverse (invertedEffects),
// with the two swapped, goes into the history with the change's, so that
// an undo puts the rows back with their keys and a redo makes the step
// again; the open rows keep their editors. History maps an effect it keeps
// through changes made outside it; both layouts are mapped as positions,
// which is right for the layout of the text the change applies to.
const relayout = StateEffect.define({
  map: (value, mapping) => ({ before: mappedLayout(value.before, mapping), after: mappedLayout(value.after, mapping) }),
});

const steps = invertedEffects.of((tr) =>
  tr.effects.filter((effect) => effect.is(relayout)).map((effect) => relayout.of({ before: effect.value.after, after: effect.value.before })),
);

const rowsLayout = StateField.define({
  create: () => [],
  update: (rows, tr) => {
    for (const effect of tr.effects) {
      if (effect.is(setLayout)) return effect.value;
      if (effect.is(relayout)) return effect.value.after;
    }
    if (!tr.docChanged || rows.length === 0) return rows;
    return mappedLayout(rows, tr.changes);
  },
});

// A row's range in a state's layout, or null for a key it does not have.
const rangeOf = (state, key) => state.field(rowsLayout).find((row) => row.key === key) ?? null;

// The key of the row a position is in: the last that starts at or before
// it.
const rowAtPosition = (state, at) => {
  let found;
  for (const row of state.field(rowsLayout)) if (row.from <= at) found = row.key;
  return found;
};

// The master's transaction for a row's: the same changes, selection, user
// event and history boundary, moved to where the row starts in the master.
//
// A click's selection ("select.pointer") goes to the master as
// "select.row-pointer", which is neither "select.pointer" nor "select".
// Not "select.pointer": CodeMirror writes the page's selection into a
// view that is told of a click's selection, even a view without the
// focus, since a click means that view is where the caret goes. In the
// master, which is hidden slide by slide, that took the page's selection
// away from the row that was clicked: the row kept the focus, but no
// caret was drawn in it, and a key typed went where the master had put
// the selection. The view tests for "select.pointer" with isUserEvent,
// which "select.row-pointer" does not match. Not "select": the history
// joins two selections made within its delay when their user events are
// equal, and "select" is what an arrow key's move is, so that an arrow
// key and a click right after it were one step for Undo Selection.
// "select.row-pointer" is still a selection to the history, so the
// moves of one drag are joined as before.
const forwarded = (key, offset, tr) => {
  const changes = [];
  tr.changes.iterChanges((fromA, toA, _fromB, _toB, inserted) => {
    changes.push({ from: fromA + offset, to: toA + offset, insert: inserted.toString() });
  });
  const annotations = [rowOf.of(key)];
  const userEvent = tr.annotation(Transaction.userEvent);
  if (userEvent !== undefined) annotations.push(Transaction.userEvent.of(tr.isUserEvent("select.pointer") ? "select.row-pointer" : userEvent));
  const isolated = tr.annotation(isolateHistory);
  if (isolated !== undefined) annotations.push(isolateHistory.of(isolated));
  if (tr.annotation(Transaction.addToHistory) === false) annotations.push(Transaction.addToHistory.of(false));
  return {
    changes,
    selection: tr.selection
      ? EditorSelection.create(
          tr.selection.ranges.map((range) => EditorSelection.range(range.anchor + offset, range.head + offset)),
          tr.selection.mainIndex,
        )
      : undefined,
    annotations,
    // The master's own filters (the title line's guard) are for typing in
    // the master: a row's edit is taken as it was made, that of the row
    // that starts the text with the guard of its own.
    filter: false,
  };
};

// The master's selection made a row's, moved to where the row starts, and
// kept out of the history: a row that takes the focus without a click (Tab,
// a header's button) changes no selection of its own, and without this an
// undo of what is typed next would put the master's cursor back in the row
// the focus came from.
//
// Not when the master's selection is wider than the row and the row shows
// the part of it in the row (widerThanRow): a match of the search across
// two rows, which a step selected in the master whole and showed in the
// row it starts in (revealMatch). The master keeps the whole match, which
// Replace replaces and the count names.
const selectionToMaster = (key, view, masterView) => {
  const range = rangeOf(masterView.state, key);
  if (range === null || widerThanRow(masterView.state, range, view.state.selection)) return;
  const { ranges, mainIndex } = view.state.selection;
  masterView.dispatch({
    selection: EditorSelection.create(
      ranges.map((r) => EditorSelection.range(r.anchor + range.from, r.head + range.from)),
      mainIndex,
    ),
    annotations: [rowOf.of(key), Transaction.addToHistory.of(false)],
    filter: false,
  });
};

// Whether the master's selection is wider than a row's range, {from, to},
// and the row's selection (an EditorSelection of the row's) is the part of
// it in the row: the one case where a focused row's selection is not the
// master's (rowsSync's rule).
const widerThanRow = (state, range, own) => {
  const { from, to } = state.selection.main;
  if (state.selection.ranges.length > 1 || own.ranges.length > 1 || (from >= range.from && to <= range.to)) return false;
  const a = Math.max(from, range.from) - range.from;
  const b = Math.min(to, range.to) - range.from;
  return b >= a && own.main.anchor === a && own.main.head === b;
};

// Whether a position of a text is between the two halves of a surrogate
// pair.
const splitsPair = (text, at) => at > 0 && at < text.length && (text.charCodeAt(at) & 0xfc00) === 0xdc00;

// Make a row's text the master's range again, after a change of the master
// the row did not make: the part that differs replaced, as one change that
// is not sent back, never between the halves of a character. The row's
// selection follows the master's when the master's cursor is in the row.
const mirror = (key, view, state) => {
  const range = rangeOf(state, key);
  if (range === null) return;
  const now = state.sliceDoc(range.from, range.to);
  const shown = view.state.doc.toString();
  const { head, anchor } = state.selection.main;
  const inside = head >= range.from && head <= range.to && anchor >= range.from && anchor <= range.to;
  const mine = view.state.selection.main;
  // Nothing to tell when the row shows the master's text and selection
  // already: a selection set again would reset the row's completion.
  if (now === shown && (!inside || (mine.anchor === anchor - range.from && mine.head === head - range.from))) return;
  let start = 0;
  while (start < now.length && start < shown.length && now[start] === shown[start]) start++;
  let end = 0;
  while (end < now.length - start && end < shown.length - start && now[now.length - 1 - end] === shown[shown.length - 1 - end]) end++;
  if (splitsPair(now, start) || splitsPair(shown, start)) start--;
  if (splitsPair(now, now.length - end) || splitsPair(shown, shown.length - end)) end--;
  view.dispatch({
    changes: now === shown ? undefined : { from: start, to: shown.length - end, insert: now.slice(start, now.length - end) },
    selection: inside ? EditorSelection.single(anchor - range.from, head - range.from) : undefined,
    annotations: mirrored.of(true),
    // The master's change as it was made: no filter of the row's (the
    // first row's title line guard) rewrites it.
    filter: false,
  });
};

// The assistant's changes a row shows: those of the master's in the row's
// range, cut to it and moved to the row (changesToRow), each kept on its
// text as the row is typed in until the next ones come. Accepting and
// rejecting on a change in a row tells the master's host, which decides.
const setRowChanges = StateEffect.define();

// A row's changes as JSON, to tell whether new ones differ.
const rowChangesShown = new WeakMap();

const rowChanges = (masterHost) =>
  StateField.define({
    create: () => [],
    update(changes, tr) {
      for (const effect of tr.effects) if (effect.is(setRowChanges)) return effect.value;
      return tr.docChanged ? changes.map((change) => moved(change, tr.changes)) : changes;
    },
    provide: (f) => EditorView.decorations.from(f, (changes) => changeDecorations(changes, masterHost)),
  });

// The master's changes in a row's range, moved to the row, as the row's: a
// change across rows shows in each, its replaced text where it starts and
// its controls where it ends.
const changesToRow = (key, view, state, field) => {
  const range = rangeOf(state, key);
  if (range === null || !field) return;
  const inside = state
    .field(field)
    .filter((change) => change.to >= range.from && change.from <= range.to)
    .map((change) => ({
      id: change.id,
      from: Math.max(change.from, range.from) - range.from,
      to: Math.min(change.to, range.to) - range.from,
      removed: change.from >= range.from ? change.removed : "",
      controls: change.to <= range.to,
    }));
  // The master's changes are a new list at each of its transactions, a
  // keystroke's in a row too: the row is told only when its part of them
  // is another than the one it shows.
  const said = JSON.stringify(inside);
  if (rowChangesShown.get(view) === said) return;
  rowChangesShown.set(view, said);
  view.dispatch({ effects: setRowChanges.of(inside), annotations: mirrored.of(true) });
};

// The master's problems in a row's range, moved to the row, as the row's.
const problemsToRow = (key, view, state) => {
  const range = rangeOf(state, key);
  if (range === null) return;
  const found = [];
  forEachDiagnostic(state, (d, from, to) => {
    if (from >= range.from && from <= range.to) found.push({ ...d, from: from - range.from, to: Math.min(to, range.to) - range.from });
  });
  view.dispatch({ ...setDiagnostics(view.state, found), annotations: mirrored.of(true) });
};

// The spoilers' folds the master offers in a row's range, moved to the
// row, as the row's: a row's gutter and keys fold its spoilers.
const foldsToRow = (key, view, state) => {
  const range = rangeOf(state, key);
  if (range === null) return;
  const inside = state.field(offered).filter((fold) => fold.from >= range.from && fold.to <= range.to);
  view.dispatch({ effects: offerFolds.of(inside.map((fold) => ({ from: fold.from - range.from, to: fold.to - range.from }))), annotations: mirrored.of(true) });
};

// The editor's search (WP5.103b of docs/PLAN.md): one search over the
// whole text, in the raw Markdown and slide by slide, asked for by a panel
// of the component's own (Wiki.App.View.SearchPanel) above the text or the
// rows. The matching is @codemirror/search's: its SearchQuery and its
// cursors, with its regular expressions and its whole-word rule, and its
// replacement of a match ($&, $1). Everything else is the wiki's, on one
// sequence of matches (eachMatch, below): the count, the marks, the
// steps, Replace and Replace all are the same matches, so that none can
// find one the others do not. The library's own panel, marks, steps and
// replacements are not used: its panel and marks belong to a view, and
// slide by slide the master is hidden; its steps and replacements start
// their cursors at the selection, where they find matches the text does
// not have (see eachMatch). What is the wiki's own:
//
// - the query the panel asks for, made the library's (searchQuery);
// - the marks of the matches, the current one (the master's selection)
//   apart: in the master over the lines it shows (masterMatches), and in
//   each open row over the row's range, found from the master's side and
//   sent to the row as the master's other marks are (matchesToRow);
// - the matches counted, at most countLimit, and told to the component
//   ("wiki-matches") with the rows' starts, after a pause in the typing
//   (countDelay): the component counts them on the closed rows' headers.
//
// A query is always a regular expression to the library: a plain query is
// one with every character escaped, and its replacement has every "$"
// doubled. The library's cursor for a plain string walks the text a
// character at a time (with Unicode's NFKD normalisation of each one): on
// 60 slides of 100 lines, 528,000 characters, a pass over the whole text
// took 65 to 90 ms, and the same query as an escaped regular expression
// under 1 ms. A plain query so matches a character as written, not every
// way Unicode can write it. `literal` keeps "\n", "\t" and "\\" in a query
// and in a replacement as the characters typed: on a wiki, "\theta" and
// "\nabla" are LaTeX.
//
// The panel's query, as the master's state holds it (searching): a
// SearchQuery, one whose `valid` is false when its text is empty or not a
// regular expression; null while the panel is closed.
const setSearching = StateEffect.define();

const searching = StateField.define({
  create: () => null,
  update: (query, tr) => {
    for (const effect of tr.effects) if (effect.is(setSearching)) query = effect.value;
    return query;
  },
});

// A text as a regular expression that matches it, character for character.
const escapedText = (text) => text.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");

// The library's query for what the panel asks for, {search, replace,
// caseSensitive, regexp, wholeWord}, on a text whose title line's "# " is
// guarded (`titled`) or not (a template's). The library is given the
// expression and the case only: whole word, the guarded "# " and the
// replacement are the wiki's (eachMatch, replacementOf), kept for the
// query in searchOptions, {guarded, wholeWord, expanded}: whether the
// replacement's "$" are expanded (a regular expression's) or written as
// they are (a plain query's).
const searchOptions = new WeakMap();

const searchQuery = (spec, titled) => {
  const text = typeof spec?.search === "string" ? spec.search : "";
  const query = new SearchQuery({
    search: spec?.regexp ? text : escapedText(text),
    replace: typeof spec?.replace === "string" ? spec.replace : "",
    caseSensitive: Boolean(spec?.caseSensitive),
    regexp: true,
    literal: true,
  });
  searchOptions.set(query, { guarded: Boolean(titled), wholeWord: Boolean(spec?.wholeWord), expanded: Boolean(spec?.regexp) });
  return query;
};

// How many matches are counted at most: the library selects at most as
// many with its "select all matches", and each one counted crosses to
// Haskell as a pair of numbers after every pause in the typing. A count
// that reaches it is shown as "1000+".
const countLimit = 1000;

// How long the typing must pause before the matches are counted again.
const countDelay = 150;

// How far into a stretch of text looked through backwards a match must
// start to be the last one before a place: one that starts nearer the
// stretch's start may be the end of a longer one that starts before it.
// The library looks back the same way.
const matchMargin = 250;

// The most marks a view shows: a regular expression such as "." matches
// every character.
const markLimit = 2000;

// The search's matches: one sequence, the matches the library's cursor
// finds going through the whole text from its start, but those that start
// in a titled text's guarded "# " (inGuard). The count, the marks, the
// steps, Replace and Replace all all take theirs from it (eachMatch).
//
// Where a cursor starts changes what it finds. A match of no length right
// where the match before ended is none (the cursor skips it), but a cursor
// that starts there finds it ("a|" in "ax" has none between the "a" and
// the "x"); and a regular expression that looks behind, or across lines,
// sees only the text from the cursor's start on ("(?<=a\n)b"). The library
// has two cursors for a regular expression: one that goes a line at a
// time (RegExpCursor), whose matches never leave their line and whose
// expression sees only its line, so that a cursor started at a line's
// start finds that line's matches as the whole text's does; and one over
// the text as a whole (MultilineRegExpCursor), for an expression that
// names a line break or a class that may hold one ("\s", "\W", "\D",
// "\n", "\r", "[^"), which must start at the text's start to find what the
// whole text's finds. eachMatch starts each there (acrossLines: the
// library's own choice of cursor).
//
// A match in the guarded "# ", and with whole word one that is not a whole
// word, is skipped here, and the iteration goes on: the library's query
// has neither a `test` nor `wholeWord` (which installs one). In the
// library's three cursors a failing test is not the same thing: the string cursor (SearchCursor) drops that candidate and goes on,
// RegExpCursor goes on to the next match, but MultilineRegExpCursor tries
// the same match again over more text and, at the text's end, stops: a
// failing test there ends the search ("\s+" on "# T\n\nword word" found
// nothing after rejecting the space of "# ", and with whole word "cat\s*"
// on "scat cat" nothing after rejecting the "cat" of "scat").
//
// What it costs, a full pass over 60 slides of 100 lines (528,000
// characters, in Node): 0.1 to 2 ms for a query of a few thousand matches
// or fewer, 5 ms for 36,000 ("e"), 13 ms for 107,000 ("\s+", across lines),
// 59 ms for 522,000 ("."). A step over a query across lines walks from the
// start to the match; one over a line at a time from the line it is in.
const acrossLines = (query) => /\\[sWDnr]|\n|\r|\[\^/.test(query.search);

// Whether a match that starts at a position is in a titled text's guarded
// "# ": no match of the search. The "# " is not the author's to change (the
// title line's guard puts it back), and a selection that would start in it
// starts after it, so such a match could be counted but never selected
// whole or replaced. A match in the title's own text, after the "# ", is
// one.
const inGuard = (query, state, from) => searchOptions.get(query)?.guarded && from < titleMark.length && state.sliceDoc(0, titleMark.length) === titleMark;

// The characters just before and just after a position of a state's text,
// each a whole grapheme cluster (findClusterBreak), as the library takes
// them.
const charsAround = (state, at) => {
  const start = Math.max(0, at - 16);
  const near = state.sliceDoc(start, Math.min(state.doc.length, at + 16));
  const i = at - start;
  return [near.slice(findClusterBreak(near, i, false), i), near.slice(i, findClusterBreak(near, i))];
};

// Whether a match is a whole word: the library's own rule (its
// regexpWordTest, @codemirror/search 6.7.2), on the document's text rather
// than the cursor's line: a match of no length is; any other is when it
// does not start between two word characters, nor end between two. Word
// characters are those of the state's language at the match
// (charCategorizer; the library asks at the selection's head, the same
// language in a page's Markdown).
const wholeWordAt = (state, from, to) => {
  if (from === to) return true;
  const word = state.charCategorizer(from);
  const [beforeStart, atStart] = charsAround(state, from);
  const [atEnd, afterEnd] = charsAround(state, to);
  const isWord = (c) => c !== "" && word(c) === CharCategory.Word;
  return !(isWord(beforeStart) && isWord(atStart)) && !(isWord(atEnd) && isWord(afterEnd));
};

// The search's matches from the place a position's line (or, across lines,
// the text) starts, each given to `visit` as the cursor gives it ({from,
// to, match}) until `visit` says true: enough. A candidate skipped (in the
// guarded "# ", or not a whole word when whole words are asked for) is
// passed over and the cursor goes on from its end, as the library's
// line-by-line cursor goes on after a rejected one: "cat" as a whole word
// in "scatcat cat" is the last "cat" alone, the cursor having found and
// passed over the "cat" of "scat" and then the one after it.
const eachMatch = (query, state, at, visit) => {
  const wholeWord = searchOptions.get(query)?.wholeWord;
  const cursor = query.getCursor(state, acrossLines(query) ? 0 : state.doc.lineAt(at).from);
  while (!cursor.next().done) {
    const match = cursor.value;
    if (inGuard(query, state, match.from) || (wholeWord && !wholeWordAt(state, match.from, match.to))) continue;
    if (visit(match)) return;
  }
};

// What a match is replaced with. A plain query's replacement is written as
// it is. A regular expression's is expanded, as JavaScript's String
// replace expands one: "$&" is the match, "$1" to "$99" its groups (a
// group that did not take part, an optional or another alternative's, is
// nothing), "$$" a dollar, and anything else (a "$" before no digit, a
// group number the expression does not have) is written as it is. Of two
// digits, the two make the group's number when the expression has that
// group, and the first alone otherwise, the second written after it.
const replacementOf = (query, match) => {
  const template = query.replace;
  if (!searchOptions.get(query)?.expanded) return template;
  const groups = match.match ?? [];
  return template.replace(/\$(\$|&|\d\d?)/g, (whole, what) => {
    if (what === "$") return "$";
    if (what === "&") return groups[0] ?? "";
    if (what.length === 2) {
      const n = Number(what);
      if (n >= 1 && n < groups.length) return groups[n] ?? "";
    }
    const n = Number(what[0]);
    if (n >= 1 && n < groups.length) return (groups[n] ?? "") + what.slice(1);
    return whole;
  });
};

// The matches of a query that overlap a range of a state, {from, to},
// none of no length (a mark of no length shows nothing), at most
// markLimit.
const matchesIn = (state, query, from, to) => {
  const found = [];
  eachMatch(query, state, from, (match) => {
    if (match.from >= to) return true;
    if (match.to > from && match.to > match.from) found.push({ from: match.from, to: match.to });
    return found.length >= markLimit;
  });
  return found;
};

// The first match at or after a position that `wanted` takes, or null:
// looked for from there on, never collected from the text's start, so
// that no count's limit stops a step.
const matchFrom = (query, state, at, wanted) => {
  let found = null;
  eachMatch(query, state, at, (match) => {
    if (match.from < at || !wanted(match)) return false;
    found = match;
    return true;
  });
  return found;
};

// The last match that starts at or before a position and that `wanted`
// takes, or null: looked for in a stretch of text before the position,
// twice as long each time it holds none, as the library looks for a
// previous match (across lines, from the text's start at once).
const matchBefore = (query, state, at, wanted) => {
  for (let size = 10000; ; size *= 2) {
    const start = acrossLines(query) ? 0 : state.doc.lineAt(Math.max(0, at - size)).from;
    let found = null;
    eachMatch(query, state, start, (match) => {
      if (match.from > at) return true;
      if (match.from >= start && wanted(match)) found = match;
      return false;
    });
    if (start === 0 || (found !== null && found.from > start + matchMargin)) return found;
  }
};

// The match a step of the search goes to from a selection, {from, to}:
// forward, the first that starts at or after the selection's end and is
// not the selection itself; back, the last that ends at or before its
// start and is not it. Past the text's end, the first of the text, and
// before its start the last: `wrapped` says so. Null when there is none.
const stepFrom = (query, state, selection, forward) => {
  const same = (m) => m.from === selection.from && m.to === selection.to;
  const found = forward
    ? matchFrom(query, state, selection.to, (m) => !same(m))
    : matchBefore(query, state, selection.from, (m) => m.to <= selection.from && !same(m));
  if (found !== null) return { match: found, wrapped: false };
  const around = forward ? matchFrom(query, state, 0, () => true) : matchBefore(query, state, state.doc.length, () => true);
  return around === null ? null : { match: around, wrapped: true };
};

// The scroll a step of the search asks for slide by slide: none.
const noScroll = StateEffect.define();

const matchMark = Decoration.mark({ class: "cm-wiki-match" });
const currentMatchMark = Decoration.mark({ class: "cm-wiki-match cm-wiki-match-current" });

// The matches' marks in the master, over the lines it shows, while the
// raw Markdown is shown (`shown`): slide by slide, the master is hidden and
// the rows show the marks. Found again at each change of the master, of
// its text, its selection or the lines it shows: the lines shown are a
// screenful.
const masterMatches = (shown) =>
  ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.decorations = this.marks(view);
      }
      update(update) {
        if (update.docChanged || update.viewportChanged || update.selectionSet || update.transactions.some((tr) => tr.effects.length > 0)) {
          this.decorations = this.marks(update.view);
        }
      }
      marks(view) {
        const query = view.state.field(searching);
        if (!query?.valid || !shown()) return Decoration.none;
        const { from: a, to: b } = view.state.selection.main;
        const seen = new Set();
        const marks = [];
        for (const range of view.visibleRanges) {
          for (const match of matchesIn(view.state, query, range.from, range.to)) {
            const at = `${match.from}:${match.to}`;
            if (seen.has(at)) continue;
            seen.add(at);
            marks.push((match.from === a && match.to === b ? currentMatchMark : matchMark).range(match.from, match.to));
          }
        }
        return Decoration.set(marks, true);
      }
    },
    { decorations: (plugin) => plugin.decorations },
  );

// The matches' marks in a row: those of the master's in the row's range,
// cut to it and moved to the row (matchesToRow), each kept on its text as
// the row is typed in until the next ones come. Set from the master's side
// only, and marked `mirrored`: a row never sends them on.
const setRowMatches = StateEffect.define();

const rowMatches = StateField.define({
  create: () => Decoration.none,
  update(marks, tr) {
    for (const effect of tr.effects) if (effect.is(setRowMatches)) return effect.value;
    return tr.docChanged ? marks.map(tr.changes) : marks;
  },
  provide: (f) => EditorView.decorations.from(f),
});


// The master's matches in a row's range, as the row's marks: the current
// one is the match the master's selection is. The row is told only when
// its marks are other than the ones it holds.
const matchesToRow = (key, view, state) => {
  const range = rangeOf(state, key);
  if (range === null) return;
  const query = state.field(searching, false) ?? null;
  const { from: a, to: b } = state.selection.main;
  const length = view.state.doc.length;
  const inside = !query?.valid
    ? []
    : matchesIn(state, query, range.from, range.to)
        .map((match) => ({
          from: Math.max(match.from, range.from) - range.from,
          to: Math.min(match.to, range.to) - range.from,
          current: match.from === a && match.to === b,
        }))
        .filter((match) => match.from < match.to && match.to <= length);
  // Compared with the marks the row's field holds now, mapped through the
  // row's changes since they were set: a change the master mirrors into
  // the row as one replacement takes away every mark inside it, though
  // the marks found again are the ones found before.
  const shown = [];
  view.state.field(rowMatches).between(0, length, (from, to, mark) => {
    shown.push({ from, to, current: mark === currentMatchMark });
  });
  if (JSON.stringify(shown) === JSON.stringify(inside)) return;
  view.dispatch({
    effects: setRowMatches.of(Decoration.set(inside.map((match) => (match.current ? currentMatchMark : matchMark).range(match.from, match.to)), true)),
    annotations: mirrored.of(true),
  });
};

// A step of the search (select.search) or a replacement of one match
// (input.replace), which selects a match: in the open row it starts in,
// the part of it in the row selected, in the middle of the window. A match
// across two rows (a regular expression with "\n", "\s" or "[^…]") has its
// row where it starts. The master is hidden, and its own scroll shows
// nothing.
const searchStep = (update) => update.transactions.some((tr) => tr.isUserEvent("select.search") || (tr.isUserEvent("input.replace") && !tr.isUserEvent("input.replace.all")));

const revealMatch = (key, view, state) => {
  const range = rangeOf(state, key);
  if (range === null) return;
  const { from, to } = state.selection.main;
  const a = Math.max(from, range.from) - range.from;
  const b = Math.min(to, range.to) - range.from;
  if (b < a || b > view.state.doc.length) return;
  const own = view.state.selection.main;
  view.dispatch({
    selection: own.anchor === a && own.head === b ? undefined : EditorSelection.single(a, b),
    effects: EditorView.scrollIntoView(EditorSelection.range(a, b), { y: "center" }),
    annotations: mirrored.of(true),
    // The master's selection, as it is: no filter of the row's (the first
    // row's title line's guard) moves it.
    filter: false,
  });
};

// The master's side: the rows a change did not come from shown the
// master's text, its problems and its folds; and, slide by slide, a
// "jump": a change the author did not make in the row with the focus (an
// undo, a redo, the next problem, the toolbar writing) that put the
// master's cursor in another row. The host then gets a "wiki-row-wanted"
// event, {key, left, close, focus}: the row to open, the row that had the
// focus (-1 for none), whether that row closes, which it does when the
// author went to the other (an undo, a redo, the next problem) and not
// when something was written there, and whether the row opened takes the
// focus. A row already open takes the focus at once. The assistant's
// edits move no cursor: the closed rows they write in open, without the
// focus.
const rowsSync = (host) =>
  EditorView.updateListener.of((update) => {
    const rows = host.wikiRows ?? new Map();
    const problems = update.transactions.some((tr) => tr.effects.some((e) => e.is(setDiagnosticsEffect)));
    const relaid = update.transactions.some((tr) => tr.effects.some((e) => e.is(relayout)));
    const folds = relaid || update.transactions.some((tr) => tr.effects.some((e) => e.is(offerFolds) || e.is(setLayout)));
    const field = host.wikiEditor?.changesField;
    const tracked =
      field !== undefined && JSON.stringify(update.startState.field(field, false) ?? []) !== JSON.stringify(update.state.field(field, false) ?? []);
    const query = update.state.field(searching, false) ?? null;
    const queried = (update.startState.field(searching, false) ?? null) !== query;
    if (!update.docChanged && !update.selectionSet && !problems && !folds && !tracked && !queried) return;
    const origin = update.transactions.map((tr) => tr.annotation(rowOf)).find((key) => key !== undefined);
    // The rows whose matches' marks are found again: every open row when
    // the query or the rows' layout changed; while the panel is open, the
    // rows a change of the text touched, and the rows the master's
    // selection left and came to (the current match is marked apart).
    // Found in a row's range, which is a slide: a keystroke costs a pass
    // over its own slide, not over the whole text.
    const remark = new Set();
    if (queried || relaid || update.transactions.some((tr) => tr.effects.some((e) => e.is(setLayout)))) for (const key of rows.keys()) remark.add(key);
    else if (query !== null) {
      if (update.docChanged) {
        const layout = update.state.field(rowsLayout);
        update.changes.iterChangedRanges((_fromA, _toA, fromB, toB) => {
          for (const row of layout) if (row.to + 1 >= fromB && row.from - 1 <= toB) remark.add(row.key);
        });
      }
      // Every row the selection's range, before and after, lies in: a
      // match across rows is marked current in each row it runs through,
      // not only in the one it starts in. (A closed row's header counts a
      // match in the row it starts in, once: that is by its start.)
      if (update.docChanged || update.selectionSet) {
        for (const state of [update.startState, update.state]) {
          const { from, to } = state.selection.main;
          for (const row of state.field(rowsLayout)) if (row.from <= to && row.to >= from) remark.add(row.key);
        }
      }
    }
    for (const [key, view] of rows) {
      if (key !== origin) mirror(key, view, update.state);
      if (problems) problemsToRow(key, view, update.state);
      if (folds) foldsToRow(key, view, update.state);
      if (tracked || folds) changesToRow(key, view, update.state, field);
      if (remark.has(key)) matchesToRow(key, view, update.state);
      // The master's selection, which a row without the focus marks
      // (keptInRow), may have come into the row or left it.
      if ((update.selectionSet || update.docChanged) && !view.hasFocus) view.dispatch({ effects: keptRefresh.of(null), annotations: mirrored.of(true) });
    }
    // A change of the master's that asks for its cursor to be seen (an
    // undo, a redo, the next problem, the toolbar writing) scrolls the open
    // row the cursor is in: the master itself is hidden.
    if (origin === undefined && update.transactions.some((tr) => tr.scrollIntoView)) {
      const shown = rows.get(rowAtPosition(update.state, update.state.selection.main.head));
      if (shown) cursorIntoView(shown);
    }
    // A step of the search, or one match replaced: the open row the match
    // starts in shows it selected.
    const stepping = origin === undefined && searchStep(update);
    if (stepping) {
      const key = rowAtPosition(update.state, update.state.selection.main.from);
      const shown = rows.get(key);
      if (shown) revealMatch(key, shown, update.state);
    }
    // A step, or its undo or redo: the component reads the rows again at
    // once ("wiki-relayout"), and decides which open. The focus follows as
    // for any other change, below; the event goes first, so that the
    // component knows a row an undo brought back before it is asked to
    // open it.
    if (relaid) host.dispatchEvent(new CustomEvent("wiki-relayout"));
    const editor = host.wikiEditor;
    if (!editor?.slidesShown() || origin !== undefined) return;
    // The row a jump leaves: the open row whose text has the focus now, if
    // any. Not the row whose text had the focus last (wikiFocusedRow):
    // that row may have been closed since, and a jump into it must open
    // it.
    const left = [...rows].find(([, view]) => view.hasFocus)?.[0];
    const want = (key, close, focus, reason) =>
      host.dispatchEvent(new CustomEvent("wiki-row-wanted", { detail: { key, left: left ?? -1, close, focus, reason } }));
    if (update.docChanged && update.transactions.some((tr) => tr.isUserEvent("input.wiki.assistant"))) {
      const written = new Set();
      // Every row a change's text touches, from its start to its end.
      update.changes.iterChangedRanges((_fromA, _toA, fromB, toB) => {
        for (const row of update.state.field(rowsLayout)) if (row.to >= fromB && row.from <= toB) written.add(row.key);
      });
      for (const key of written) if (key !== undefined && !rows.has(key)) want(key, false, false, "assistant");
      return;
    }
    // Replace all writes in every slide with a match and moves no cursor:
    // no row opens, and the headers count what is left.
    if (update.transactions.some((tr) => tr.isUserEvent("input.replace.all"))) return;
    // A step of the search, or one match replaced: the row the match
    // starts in opens, as a jump's does, and shows it selected. The row
    // left does not close, unlike after an undo: an author stepping through
    // the matches keeps the rows he opened, and a step back finds its row
    // still open. The focus stays where it is, in the search's panel, so
    // that Enter there goes on stepping; only a row's text that had the
    // focus (F3 pressed there) gives it to the match's row, since a row
    // with the focus has the master's selection.
    if (stepping) {
      const target = rowAtPosition(update.state, update.state.selection.main.from);
      if (target === undefined || target === left) return;
      const open = rows.get(target);
      if (left !== undefined) {
        host.wikiFocusedRow = target;
        open?.focus();
      }
      // A row opened by the step shows the match once it is there
      // (attachRow).
      if (!open) host.wikiRevealRow = target;
      want(target, false, left !== undefined, "search");
      return;
    }
    // The rule this listener keeps, the one place every change of the
    // master's passes: while a row's text has the focus, the master's
    // selection is that row's, moved by the row's start; or, for a match of
    // the search wider than the row (across two rows), the row's selection
    // is the part of the master's in the row (widerThanRow), and the master
    // keeps the whole match. A row's own
    // transactions keep it (forwarded); the master's changes the row did
    // not make (an undo, a redo, a structural step or its undo, the next
    // problem, a toolbar command) bring the row's selection with them when
    // the cursor stays in the row (mirror, above), and otherwise move the
    // focus to the cursor's row: an open row takes it, a closed one opens
    // with it (the component, on "wiki-row-wanted"), and the row left
    // closes after an undo, a redo or the next problem. With no row's text
    // focused, a write at the cursor opens the cursor's row the same way.
    if (!(update.docChanged || update.selectionSet)) return;
    const target = rowAtPosition(update.state, update.state.selection.main.head);
    if (target === undefined || target === left) return;
    const undoing = update.transactions.some((tr) => tr.isUserEvent("undo"));
    const redoing = update.transactions.some((tr) => tr.isUserEvent("redo"));
    // A structural step of the component's own (a move, a delete, a new
    // slide) made from a header or the toolbar: the step gives the focus
    // itself (the next header, the new row).
    if (relaid && left === undefined && !undoing && !redoing) return;
    const reason = editor.jumping() ? "problem" : undoing ? "undo" : redoing ? "redo" : "write";
    host.wikiFocusedRow = target;
    const open = rows.get(target);
    if (open) {
      open.focus();
      cursorIntoView(open);
    }
    want(target, reason !== "write" && left !== undefined, true, reason);
  });

// Scroll a row's cursor into view: CodeMirror's focus does not scroll, and
// a row opened or focused by a jump (an undo, the next problem) may be
// below or above the window.
const cursorIntoView = (view) => view.dispatch({ effects: EditorView.scrollIntoView(view.state.selection.main.head, { y: "nearest" }), annotations: mirrored.of(true) });

// Put the row with this key of the master's layout in `rowHost`: a
// CodeMirror over its range of the master's text, the master being the
// CodeMirror in `masterHost`. With `focus`, the row takes the focus. Its
// cursor starts where the master's is, when that is in the row (it opened
// where an undo or a problem took the master's cursor), and at its start
// otherwise. A row already in the host gives way. Nothing without a
// master, or for a key the layout does not have.
export function attachRow(masterHost, rowHost, key, focus) {
  const master = masterHost.wikiEditor;
  if (!master || !rowHost.isConnected) return;
  rowHost.wikiRow?.destroy();
  const masterView = master.view;
  const range = rangeOf(masterView.state, key);
  if (range === null) return;
  // The history's keys, each run on the master's history: the undo and
  // redo of changes and of selections.
  const keys = historyKeymap.map((binding) => ({ ...binding, run: () => binding.run(masterView) }));
  // Backspace at the row's start, and Delete at its end, delete the
  // character before or after the row in the master's text, as they would
  // in one editor: a row's edges are not the text's. Without this a key
  // typed there did nothing, which loses a key a fast typist meant for
  // the line break above a heading just taken away, before the pause after
  // which the rows join. The change is the row's (rowOf): it moves no focus
  // and opens no other row.
  const acrossEdge = (forward) => (rowView) => {
    const { selection } = rowView.state;
    const cursor = selection.main;
    if (selection.ranges.length > 1 || !cursor.empty || cursor.head !== (forward ? rowView.state.doc.length : 0)) return false;
    const now = rangeOf(masterView.state, key);
    if (now === null) return false;
    const { doc } = masterView.state;
    const at = forward ? now.to : now.from;
    if (forward ? at >= doc.length : at <= 0) return false;
    const pair = forward ? doc.sliceString(at, at + 2) : doc.sliceString(Math.max(0, at - 2), at);
    const size = pair.length === 2 && pair.codePointAt(0) > 0xffff ? 2 : 1;
    masterView.dispatch({
      changes: forward ? { from: at, to: at + size } : { from: at - size, to: at },
      annotations: rowOf.of(key),
      userEvent: forward ? "delete.forward" : "delete.backward",
    });
    return true;
  };
  // Enter in the row (markupEnter in the master): Haskell is asked about
  // the master's text at the row's cursor, and the answer is made in the
  // row, which sends it on to the master as it sends its typing. A row's
  // own text does not hold what the rows above left open (a fence, which
  // makes the row's lines code); the master's text, cut where the master's
  // starts say (enterStarts), does. A row the
  // master does not hold as it is (a moment between the two), or a
  // cursor's line that starts before the row, is a plain line break. The
  // numbers of a list's items past the row's end are not the row's to
  // change: there the new item is written and no number changed.
  const rowEnter = {
    key: "Enter",
    run: (rowView) => {
      const now = rangeOf(masterView.state, key);
      const { state } = rowView;
      const { main } = state.selection;
      const master = masterView.state;
      const usable =
        now !== null &&
        state.selection.ranges.length === 1 &&
        main.empty &&
        master.sliceDoc(now.from, now.to) === state.doc.toString() &&
        master.doc.lineAt(now.from + main.head).from === now.from + state.doc.lineAt(main.head).from;
      const answer = usable ? askEnter(masterHost, master, now.from + main.head) : null;
      const transaction = answer === null ? null : (enterAnswered(state, main.head, answer) ?? enterAnswered(state, main.head, { ...answer, renumbered: [] }));
      if (transaction === null) return insertNewline(rowView);
      rowView.dispatch(transaction);
      return true;
    },
    shift: insertNewline,
  };
  const { anchor, head } = masterView.state.selection.main;
  const inside = (at) => at >= range.from && at <= range.to;
  const titled = masterHost.dataset.titleLine !== "false";
  const view = new EditorView({
    state: EditorState.create({
      doc: masterView.state.sliceDoc(range.from, range.to),
      selection: inside(anchor) && inside(head) ? EditorSelection.single(anchor - range.from, head - range.from) : undefined,
      extensions: [
        // As the master's: a "\r" is a character of the text, not a line
        // break, so that the row's offsets are the master's.
        EditorState.lineSeparator.of("\n"),
        EditorView.clipboardInputFilter.of((pasted) => pasted.replace(/\r\n?/g, "\n")),
        // The page's title line is the first line of the row that starts
        // the text, whichever row that is now.
        titled ? titleLineWhile(() => rangeOf(masterView.state, key)?.from === 0) : [],
        master.rowExtensions,
        rowChanges(masterHost),
        rowMatches,
        keptInRow(masterView, key),
        keymap.of([
          rowEnter,
          ...keys,
          { key: "Backspace", run: acrossEdge(false) },
          { key: "Delete", run: acrossEdge(true) },
          ...textKeys,
          ...foldKeys,
        ]),
        EditorView.lineWrapping,
        // The row's text is named by its title on the header.
        EditorView.contentAttributes.of({ "aria-labelledby": `slide-row-title-${key}`, ...wordAttributes }),
        EditorView.domEventHandlers({
          focus: (_event, focused) => {
            masterHost.wikiFocusedRow = key;
            selectionToMaster(key, focused, masterView);
            masterHost.wikiEditor?.textFocused();
            return false;
          },
          // A press in the row's text, which may have the focus already
          // (the preview's window was used meanwhile): the preview shows
          // the cursor's slide again, as on a focus.
          pointerdown: () => {
            masterHost.wikiEditor?.textFocused();
            return false;
          },
          // Selected text dragged out of this row: where it is in the
          // master's text, and the text it is in, for a drop in another
          // row (below). CodeMirror keeps a drag in the view it started in,
          // and a row cannot take text out of another.
          dragstart: (_event, dragged) => {
            const now = rangeOf(masterView.state, key);
            const { from, to } = dragged.state.selection.main;
            masterHost.wikiRowDrag = now === null || from === to ? null : { key, from: now.from + from, to: now.from + to, doc: masterView.state.doc };
            return false;
          },
          dragend: () => {
            delete masterHost.wikiRowDrag;
            return false;
          },
          // Text dragged from another row of the same master moves, as it
          // does in one editor: one change of the master's, the source
          // taken out and the text put in where it is dropped, one step of
          // the history (move.drop), the text put in selected. With the
          // platform's copy key (Alt on a Mac, Ctrl elsewhere, as
          // CodeMirror decides), or when the master's text changed since
          // the drag started, the drop is CodeMirror's own: the text is put
          // in, and the source stays. A drop in the same row, and one from
          // outside the page, are CodeMirror's own too.
          drop: (event, here) => {
            const drag = masterHost.wikiRowDrag;
            if (!drag || drag.key === key || event.dataTransfer?.files?.length) return false;
            delete masterHost.wikiRowDrag;
            const copying = /Mac/.test(navigator.platform) ? event.altKey : event.ctrlKey;
            const now = rangeOf(masterView.state, key);
            if (copying || now === null || drag.doc !== masterView.state.doc) return false;
            const at = now.from + here.posAtCoords({ x: event.clientX, y: event.clientY }, false);
            const changes = masterView.state.changes([
              { from: drag.from, to: drag.to },
              { from: at, insert: masterView.state.sliceDoc(drag.from, drag.to) },
            ]);
            event.preventDefault();
            here.focus();
            masterView.dispatch({
              changes,
              selection: { anchor: changes.mapPos(at, -1), head: changes.mapPos(at, 1) },
              userEvent: "move.drop",
              scrollIntoView: true,
            });
            return true;
          },
          // The browser's own undo and redo (a menu, a gesture) are the
          // master's too.
          beforeinput: (event) => {
            if (event.inputType === "historyUndo") undo(masterView);
            else if (event.inputType === "historyRedo") redo(masterView);
            else return false;
            event.preventDefault();
            return true;
          },
        }),
      ],
    }),
    dispatchTransactions: (trs, rowView) => {
      rowView.update(trs);
      // What the master told the row (mirrored: its text, problems, folds,
      // changes) goes no further, nor does a selection a filter of the row's
      // own (the title line's guard) set on it.
      for (const tr of trs) {
        if (tr.annotation(mirrored) || (!tr.docChanged && !tr.selection)) continue;
        const now = rangeOf(masterView.state, key);
        if (now !== null) masterView.dispatch(forwarded(key, now.from, tr));
      }
    },
  });
  rowHost.replaceChildren(view.dom);
  masterHost.wikiRows ??= new Map();
  masterHost.wikiRows.set(key, view);
  problemsToRow(key, view, masterView.state);
  foldsToRow(key, view, masterView.state);
  changesToRow(key, view, masterView.state, master.changesField);
  matchesToRow(key, view, masterView.state);
  // A row a step of the search opened (rowsSync): the match selected and
  // in the middle of the window, before the row takes the focus, if it
  // does, which gives the row's selection to the master.
  const revealed = masterHost.wikiRevealRow === key;
  if (revealed) {
    delete masterHost.wikiRevealRow;
    revealMatch(key, view, masterView.state);
  }
  const characterRange = () => {
    const now = rangeOf(masterView.state, key);
    return now === null ? [] : charactersOfAll(masterView.state.doc.toString(), [now.from, now.to]);
  };
  rowHost.wikiRow = {
    view,
    key,
    text: () => view.state.doc.toString(),
    range: characterRange,
    selection: () => {
      const { anchor: a, head: h } = view.state.selection.main;
      return charactersOfAll(view.state.doc.toString(), [a, h]);
    },
    select: (a, h) => {
      const [from, to] = unitsOfAll(view.state.doc.toString(), [a, h]);
      view.dispatch({ selection: EditorSelection.single(from, to) });
      view.focus();
    },
    completing: () => completionStatus(view.state) ?? "",
    completionReady: () => master.completionReady(view),
    completionAnswered: () => master.completionAnswered(view),
    completionTakesKeys: () => master.completionTakesKeys(view),
    hasFocus: () => view.hasFocus,
    destroy: () => {
      if (masterHost.wikiRows?.get(key) === view) masterHost.wikiRows.delete(key);
      view.destroy();
      if (rowHost.wikiRow?.view === view) delete rowHost.wikiRow;
    },
  };
  if (focus) {
    view.focus();
    if (!revealed) cursorIntoView(view);
  }
}

// Put CodeMirror in `host` in place of `textarea`, with `original`, the
// Markdown the textarea was made with, if the textarea still holds it (the
// browser has normalised the textarea's line endings) or else what was typed
// into it meanwhile. A CodeMirror already in the host for another textarea
// (the page was loaded again, which makes a new one) gives way to the new
// one, which has none of its undo. `codeTokens` highlights fenced code
// (islands.js).
// Scroll rendered Markdown with line markers (span.source-line[data-line],
// Wiki.Core.Markdown.Render's renderLines) to the block of a source line:
// the last block that starts at or before it, near the top of the pane.
function followLine(container, line) {
  const target = markerOf(container, line);
  if (target === null) return;
  const top = target.getBoundingClientRect().top - container.getBoundingClientRect().top + container.scrollTop;
  container.scrollTop = Math.max(0, top - 16);
}

// The marker of the block a source line is in: the last block that starts
// at or before the line, or null for rendered Markdown without markers.
function markerOf(container, line) {
  let target = null;
  for (const marker of container.querySelectorAll(".source-line")) {
    if (Number(marker.dataset.line) <= line) target = marker;
    else break;
  }
  return target;
}

// Where a page's text starts after its title line and the blank lines under
// it: the end, for a text that is only its title line.
function textStartOf(doc) {
  if (!doc.startsWith("# ")) return 0;
  let at = doc.indexOf("\n");
  if (at < 0) return doc.length;
  at += 1;
  for (;;) {
    const next = doc.indexOf("\n", at);
    const line = next < 0 ? doc.slice(at) : doc.slice(at, next);
    if (line.trim() !== "") return at;
    if (next < 0) return doc.length;
    at = next + 1;
  }
}

// The page's title line (WP5.39 of docs/PLAN.md): the text starts with "# "
// and the page's title, which the component reads from it. The "# " stays:
// a change that takes it away, or adds a "#" to it, is followed by one that
// makes the start of the first line "# " again, and a selection that would
// start inside the "# " starts after it.
//
// `applies` says, at each transaction, whether the guard is on: always in
// the master, and in a row of the slide mode only while that row starts
// the text, which a re-cut or an undo can change after the row's editor
// was made.
const titleMark = "# ";
const titleLineWhile = (applies) => [
  EditorState.transactionFilter.of((tr) => {
    if (!tr.docChanged || !applies()) return tr;
    const first = tr.newDoc.line(1).text;
    if (first.startsWith(titleMark)) return tr;
    const marks = /^#*[ \t]*/.exec(first)[0];
    // The selection is put right in the same step: the filter that keeps it
    // out of the "# " has already seen this transaction, without the "# ".
    const repair = ChangeSet.of([{ from: 0, to: marks.length, insert: titleMark }], tr.newDoc.length);
    const after = (at) => Math.max(at, titleMark.length);
    const mapped = tr.newSelection.map(repair);
    const selection = EditorSelection.create(
      mapped.ranges.map((r) => EditorSelection.range(after(r.anchor), after(r.head))),
      mapped.mainIndex,
    );
    return [tr, { changes: repair, selection, sequential: true }];
  }),
  EditorState.transactionFilter.of((tr) => {
    const doc = tr.newDoc;
    if (!applies() || !doc.sliceString(0, titleMark.length).startsWith(titleMark)) return tr;
    const sel = tr.newSelection;
    if (!sel.ranges.some((r) => r.from < titleMark.length)) return tr;
    const after = (at) => Math.max(at, titleMark.length);
    const moved = EditorSelection.create(
      sel.ranges.map((r) => EditorSelection.range(after(r.anchor), after(r.head))),
      sel.mainIndex,
    );
    return [tr, { selection: moved, sequential: true }];
  }),
];
const titleLine = titleLineWhile(() => true);

// What the editor of a page tells the preview beside it and the preview in a
// window of its own (WP5.36 of docs/PLAN.md): the line being written (the
// cursor's, or the top one while the text is scrolled), and to the window
// the text and the caret's line too, on the "wiki-live-preview" channel (wiki-app/jsbits/editor.js's
// wiki_live_listen), keyed by the page (the host's data-live-key). A window
// that starts listening says hello, and is told what there is.
function following(host) {
  const key = host.dataset.liveKey ?? "";
  // The page this CodeMirror's text is of (data-live-page), read once when
  // the editor is attached: the window, which listens by path, looks the
  // text's mentions up as of this page. The host is kept when the editor
  // reloads for another page at the same path, and its attribute changes
  // before this editor is destroyed; the text this editor still sends then
  // is the old page's, and goes with the old page's id.
  const page = host.dataset.livePage ?? "";
  const channel = typeof BroadcastChannel === "function" && key !== "" ? new BroadcastChannel("wiki-live-preview") : null;
  let view = null;
  let line = 1;
  // The caret's line, which the window shows the slide of when it shows
  // one: a scroll of the text changes the line followed, not this one.
  let caret = 1;
  let timer = null;
  // Where the window was scrolled when the preview was shown alone, to go
  // back to with the text.
  let windowAt = null;
  let windowTimer = null;
  // The preview's second scrolls, a moment after the text changed or the
  // pane was shown.
  const paneTimers = new Set();
  // Once the editor has gone (stop): nothing more is sent, scrolled or
  // waited for. A scroll of the text is told by an event the browser
  // dispatches in its next frame, which can come after the editor went,
  // and the channel is closed by then: posting on it throws.
  let stopped = false;
  const later = (run, ms) => {
    const id = setTimeout(() => {
      paneTimers.delete(id);
      run();
    }, ms);
    paneTimers.add(id);
  };
  const pane = () => host.closest(".editor-form")?.querySelector(".editor-preview");
  // The preview shown alone scrolls with the window: the block of the line
  // goes to just under the page's header and the editor's bar, which stay
  // at the top.
  const scrollWindow = () => {
    const p = pane();
    if (!p || p.offsetParent === null) return;
    if (!host.closest(".editor-form")?.classList.contains("previewing")) return;
    const target = markerOf(p, line);
    if (target === null) return;
    const header = document.querySelector(".wiki-header");
    const top = host.closest(".editor-form")?.querySelector(".editor-top");
    const offset = (header?.offsetHeight ?? 0) + (top?.offsetHeight ?? 0) + 12;
    window.scrollTo(0, Math.max(0, target.getBoundingClientRect().top + window.scrollY - offset));
  };
  const scrollPane = () => {
    const p = pane();
    if (p && p.offsetParent !== null) followLine(p, line);
  };
  // With the text goes how the preview shows a presentation, as JSON the
  // component keeps on the host (data-live-slides: "deck" or "slide"; ""
  // for a document, which sends no field). Which slide is the window's to
  // find, from the text and the line sent with it.
  const send = () => {
    clearTimeout(timer);
    timer = null;
    if (view === null || stopped) return;
    const slides = host.dataset.liveSlides ?? "";
    channel?.postMessage({ key, text: view.state.doc.toString(), title: host.dataset.liveTitle ?? "", line, caret, ...(slides === "" ? {} : { slides: JSON.parse(slides) }), ...(page === "" ? {} : { page }) });
  };
  const sendSoon = () => {
    if (stopped) return;
    clearTimeout(timer);
    timer = setTimeout(send, 150);
  };
  // The page's title is typed outside CodeMirror: the component keeps it on
  // the host (data-live-title), and a change of it is sent as the text's is.
  // So is a change of how the preview shows a presentation
  // (data-live-slides), which the cursor's moves do not change: the line
  // travels on its own.
  const titles = channel === null ? null : new MutationObserver(sendSoon);
  titles?.observe(host, { attributes: true, attributeFilter: ["data-live-title", "data-live-slides"] });
  // The editor goes: what is typed but not sent yet is sent first, so that
  // the window keeps the text as it was last typed.
  const gone = () => {
    if (timer !== null) send();
    channel?.postMessage({ key, closed: true });
  };
  // Closing the editor's tab, or leaving its page, destroys no editor; the
  // page's pagehide is the last word the window can be told. A page the
  // browser brings back from its cache (pageshow, persisted) speaks again.
  const hidden = () => gone();
  const shown = (event) => {
    if (event.persisted) send();
  };
  if (channel !== null) {
    channel.onmessage = (event) => {
      if (event.data?.hello === key) send();
    };
    window.addEventListener("pagehide", hidden);
    window.addEventListener("pageshow", shown);
  }
  return {
    start: (v) => {
      view = v;
      line = v.state.doc.lineAt(v.state.selection.main.head).number;
      caret = line;
      send();
    },
    // The text changed, or the line followed did, with the caret's line
    // when the caret moved (not for a scroll). The preview beside the text
    // follows at once, and again once it has rendered the new text; the
    // window is told when the typing pauses.
    moved: (newLine, textToo, caretLine) => {
      if (stopped) return;
      line = newLine;
      if (caretLine !== undefined) caret = caretLine;
      scrollPane();
      if (textToo) later(scrollPane, 400);
      if (channel === null) return;
      if (textToo) {
        sendSoon();
      } else if (timer === null) {
        channel.postMessage({ key, line, caret });
      }
    },
    // The preview was shown alone: the window goes to the block being
    // edited, now and once the preview has rendered the text.
    // The preview is about to be shown alone: where the window is, with
    // the text, is kept for the way back. Taken before the switch, since the
    // page's height changes with it.
    previewShowing: () => {
      windowAt = window.scrollY;
    },
    previewShown: () => {
      if (stopped) return;
      scrollWindow();
      clearTimeout(windowTimer);
      windowTimer = setTimeout(scrollWindow, 400);
    },
    // The text was shown again: the window goes back to where it was, and
    // the preview's second scroll, if not done yet, is not done.
    textShown: () => {
      clearTimeout(windowTimer);
      windowTimer = null;
      if (windowAt === null) return;
      const y = windowAt;
      windowAt = null;
      window.scrollTo(0, y);
      // And once the text is laid out again, which the switch back started.
      requestAnimationFrame(() => {
        if (!stopped) window.scrollTo(0, y);
      });
    },
    // The preview beside the text was switched on: it goes to the line
    // followed meanwhile, now and once it has rendered.
    paneShown: () => {
      if (stopped) return;
      scrollPane();
      later(scrollPane, 400);
    },
    // One of the editor's views took the focus, or a pointer was pressed in
    // its text: the preview beside the text is told by an event on the
    // host, and the window by a message of its own, with nothing else in
    // it. A window of an older release reads
    // it as a message without a text or a line, which changes nothing.
    focused: () => {
      if (stopped) return;
      host.dispatchEvent(new CustomEvent("wiki-text-focus"));
      channel?.postMessage({ key, focus: true });
    },
    // A file was uploaded to the page: the window fetches the page's
    // attachments again, so that the reference about to be typed resolves.
    uploaded: () => {
      if (!stopped) channel?.postMessage({ key, attachments: true });
    },
    // The editor goes: the window told, and then nothing more, whatever
    // event or timer comes after.
    stop: () => {
      if (stopped) return;
      titles?.disconnect();
      window.removeEventListener("pagehide", hidden);
      window.removeEventListener("pageshow", shown);
      gone();
      stopped = true;
      clearTimeout(timer);
      clearTimeout(windowTimer);
      for (const id of paneTimers) clearTimeout(id);
      paneTimers.clear();
      channel?.close();
    },
  };
}

export function attach(textarea, host, original, codeTokens) {
  for (const editor of editors) if (!editor.host.isConnected) editor.destroy();
  if (!textarea.isConnected || !host.isConnected) return;
  const before = host.wikiEditor;
  if (before?.textarea === textarea) return;
  // A new master has no rows yet, nor a row that had the focus.
  delete host.wikiFocusedRow;
  const hadFocus = before ? before.hasFocus() : false;
  before?.destroy();

  const typed = textarea.value;
  const untouched = typed === String(original).replace(/\r\n?/g, "\n");
  const doc = untouched ? String(original) : typed;
  const clamp = (at) => Math.min(Math.max(at, 0), doc.length);
  const changes = tracking(host);
  const completion = completions(host);
  // Whether a presentation is edited slide by slide, its rows typing into
  // this master: the component says (slidesMode). The master's completion
  // is quiet then (masterCompletion), and its focus goes to a row.
  let bySlide = false;
  // Whether the change being made is the author going somewhere (the next
  // problem), which a jump from row to row closes the row left for.
  let going = false;
  const follow = following(host);
  // The selection last told, in characters, as "from:to" ("" for none),
  // and whether it was empty.
  let toldSelection = "";
  let toldEmpty = true;
  // The cursor's line last told by a "wiki-cursor-line" event.
  let toldLine = 0;
  // The search's matches, counted (countMatches) and told to the component
  // as a "wiki-matches" event, whose detail is JSON {valid, capped,
  // matches: [[from, to]], rows: [[key, from]]}: whether the query can
  // match at all, whether the count stopped at countLimit, the matches,
  // and the rows' layout of the same text, in characters. The count waits
  // for a pause in the typing (countSoon).
  // A step's scroll to its match: in the middle of the master's text in
  // the raw Markdown, and none slide by slide, where the master is hidden
  // and the match's row scrolls instead (rowsSync).
  const matchInView = (range) => (bySlide ? noScroll.of(null) : EditorView.scrollIntoView(range, { y: "center" }));
  // A match selected as a step of the search selects it.
  const selectMatch = (match) =>
    view.dispatch({
      selection: EditorSelection.single(match.from, match.to),
      effects: matchInView(EditorSelection.range(match.from, match.to)),
      userEvent: "select.search",
    });
  let countTimer = null;
  const countMatches = () => {
    clearTimeout(countTimer);
    countTimer = null;
    const query = view.state.field(searching);
    if (query === null) return;
    const found = [];
    let capped = false;
    if (query.valid) {
      eachMatch(query, view.state, 0, (match) => {
        if (found.length === 2 * countLimit) {
          capped = true;
          return true;
        }
        found.push(match.from, match.to);
        return false;
      });
    }
    const layout = view.state.field(rowsLayout);
    const chars = charactersOfAll(view.state.doc.toString(), [...found, ...layout.map((row) => row.from)]);
    const matches = [];
    for (let i = 0; i < found.length; i += 2) matches.push([chars[i], chars[i + 1]]);
    const rows = layout.map((row, i) => [row.key, chars[found.length + i]]);
    host.dispatchEvent(new CustomEvent("wiki-matches", { detail: JSON.stringify({ valid: query.valid, capped, matches, rows }) }));
  };
  const countSoon = () => {
    clearTimeout(countTimer);
    countTimer = setTimeout(countMatches, countDelay);
  };

  // A textarea nobody has typed in has its cursor at the start, which is
  // the title line's "#": the cursor starts instead where the page's text
  // does, after the title line and the blank lines under it.
  // A template's first line is not its title (WP5.39): the host says so.
  const titled = host.dataset.titleLine !== "false";
  const untyped = titled && textarea.selectionStart === 0 && textarea.selectionEnd === 0;
  const textStart = untyped ? clamp(textStartOf(doc)) : 0;
  const state = EditorState.create({
    doc,
    selection: untyped
      ? EditorSelection.single(textStart)
      : EditorSelection.single(clamp(textarea.selectionStart), clamp(textarea.selectionEnd)),
    extensions: [
      EditorState.lineSeparator.of("\n"),
      // Pasted text as a textarea takes it: with its line endings made "\n".
      EditorView.clipboardInputFilter.of((text) => text.replace(/\r\n?/g, "\n")),
      history(),
      titled ? titleLine : [],
      changes.extensions,
      masterCompletion.of(completion.extension),
      // Enter continues a list or a quotation (markupEnter), except while
      // the completion's list is open, when it may choose (the
      // completion's keys come first); Shift+Enter is a line break, as
      // Enter is in the textarea before CodeMirror has loaded. Tab and the
      // toolbar's shortcuts are the component's (the form's keydown).
      keymap.of([markupEnter(host), ...historyKeymap, ...textKeys, ...foldKeys]),
      enterStarts,
      EditorView.lineWrapping,
      new LanguageSupport(wikiMarkdown),
      syntaxHighlighting(highlighter),
      decorations(codeTokens),
      unclosedMath,
      keptSelection,
      focusTelling,
      lintGutter(),
      folding,
      rowsLayout,
      steps,
      // The search's: the panel's query, and the marks of its matches.
      searching,
      masterMatches(() => !bySlide),
      rowsSync(host),
      EditorView.contentAttributes.of({ "aria-label": textarea.getAttribute("aria-label") ?? "", ...wordAttributes }),
      filesLeftToPanes,
      // The browser's focus event, as it comes: CodeMirror tells its
      // plugins of the focus some milliseconds later (focusTelling).
      EditorView.domEventHandlers({
        focus: () => {
          follow.focused();
          return false;
        },
        // A press in the text, which may have the focus already (the
        // preview's window was used meanwhile): as a focus.
        pointerdown: () => {
          follow.focused();
          return false;
        },
      }),
      EditorView.updateListener.of((update) => {
        if (update.docChanged || update.selectionSet) {
          const head = update.state.doc.lineAt(update.state.selection.main.head).number;
          follow.moved(head, update.docChanged, head);
        }
        if (update.docChanged) {
          const input = new CustomEvent("wiki-input", { detail: update.state.doc.toString() });
          input.cursorLine = update.state.doc.lineAt(update.state.selection.main.head).number;
          host.dispatchEvent(input);
        }
        // The cursor's line, when it is another: the slide the preview
        // shows follows it (WP5.97).
        if (update.docChanged || update.selectionSet) {
          const line = update.state.doc.lineAt(update.state.selection.main.head).number;
          if (line !== toldLine) {
            toldLine = line;
            host.dispatchEvent(new CustomEvent("wiki-cursor-line", { detail: line }));
          }
        }
        const before = update.startState.field(changes.field).length;
        const after = update.state.field(changes.field).length;
        if (before !== after) host.dispatchEvent(new CustomEvent("wiki-changes", { detail: after }));
        // While the search's panel is open, the matches are counted again
        // after a pause in the typing, or at once after a replacement, and
        // when the rows' layout changed, which the counts per row are of.
        if (update.state.field(searching) !== null) {
          if (update.transactions.some((tr) => tr.isUserEvent("input.replace"))) countMatches();
          else if (update.docChanged || update.transactions.some((tr) => tr.effects.some((e) => e.is(setLayout) || e.is(relayout)))) countSoon();
        }
        if (update.docChanged || update.selectionSet) {
          const { from, to } = update.state.selection.main;
          const empty = from === to;
          // A cursor moved with nothing selected, after nothing selected,
          // is nothing new, and costs nothing to find out.
          if (empty && toldEmpty) return;
          const upTo = update.state.sliceDoc(0, to);
          const said = empty ? "" : `${characters(upTo, from)}:${characters(upTo, to)}`;
          toldEmpty = empty;
          if (said !== toldSelection) {
            toldSelection = said;
            const [start, end] = empty ? [0, 0] : said.split(":").map(Number);
            host.dispatchEvent(new CustomEvent("wiki-selection", { detail: { from: start, to: end } }));
          }
        }
      }),
    ],
  });

  const focused = hadFocus || document.activeElement === textarea;
  const scrolled = textarea.scrollTop;
  const view = new EditorView({ state });
  host.replaceChildren(view.dom);
  view.scrollDOM.scrollTop = scrolled;
  if (focused) {
    view.focus();
    // Slide by slide the master is hidden (display: none) and cannot take
    // the focus, and the textarea is hidden from now on too. The row the
    // cursor is in takes the focus once the component has made it, some
    // tasks later, and a key typed meanwhile would go to no text. So the
    // master holds the focus until then: its host is marked to be drawn
    // out of sight rather than not at all, which lets it be focused, and
    // the mark goes when the master loses the focus (to the row). A key
    // typed meanwhile goes into the master's text, which the row is made
    // from.
    if (document.activeElement !== view.contentDOM) {
      host.dataset.holdsFocus = "true";
      view.contentDOM.addEventListener("focusout", () => delete host.dataset.holdsFocus, { once: true });
      view.focus();
    }
  }
  // Scrolling the text, the preview follows its top line. The listener
  // goes with the editor (destroy), before the channel it reports on.
  const scrolledText = () => {
    const top = view.lineBlockAtHeight(view.scrollDOM.scrollTop).from;
    follow.moved(view.state.doc.lineAt(top).number, false);
  };
  view.scrollDOM.addEventListener("scroll", scrolledText);
  follow.start(view);

  // The text takes the focus: the master's, or slide by slide the row the
  // master's cursor is in, if it is open (the component opens it
  // otherwise, on the "wiki-row-wanted" its change sent).
  const focusText = () => {
    if (!bySlide) return view.focus();
    const key = rowAtPosition(view.state, view.state.selection.main.head);
    const row = host.wikiRows?.get(key);
    if (row) {
      row.focus();
      cursorIntoView(row);
    }
  };

  const editor = {
    textarea,
    host,
    // The master's view, and what a row of the slide mode shares with it
    // (attachRow): the completion, which asks the master's host, the
    // Markdown as it is drawn, the words' attributes and the files' guard.
    view,
    changesField: changes.field,
    // A row took the focus: told as the master's taking it is.
    textFocused: () => follow.focused(),
    rowExtensions: [
      completion.extension,
      new LanguageSupport(wikiMarkdown),
      syntaxHighlighting(highlighter),
      decorations(codeTokens),
      unclosedMath,
      lintGutter(),
      folding,
      filesLeftToPanes,
    ],
    // Whether the presentation is edited slide by slide, its rows typing
    // into the master: the master's completion is then off, and its focus
    // goes to a row (focus below).
    // The mode is set before the master's transaction, so that what the
    // transaction's update reads of it (the search's marks in the master,
    // drawn in the raw Markdown only) is the new mode.
    slidesMode: (on) => {
      const was = bySlide;
      bySlide = on;
      if (on !== was) {
        // A walk through a "/" command's places in the master ends as the
        // master is hidden: the rows are typed in from now on.
        if (on) {
          closeCompletion(view);
          if (walkOf(view.state) !== null) clearSnippet(view);
        }
        view.dispatch({ effects: masterCompletion.reconfigure(on ? completion.quiet : completion.extension) });
      }
    },
    slidesShown: () => bySlide,
    // The whole text's undo (true) or redo (false), as Ctrl+Z and Ctrl+Y
    // in a row run it.
    history: (undoing) => (undoing ? undo(view) : redo(view)),
    jumping: () => going,
    // The rows' layout Haskell cut `text` into, as JSON [[key, from, to]]
    // in characters, in the order of the text: taken only if the master
    // still holds that text (a re-cut of an older text is dropped, and the
    // next comes). Whether it was taken.
    setRows: (text, json) => {
      const all = view.state.doc.toString();
      if (text !== all) return false;
      let given = [];
      try {
        given = JSON.parse(json);
      } catch {
        return false;
      }
      const rows = (Array.isArray(given) ? given : []).filter((r) => Array.isArray(r) && r.length === 3);
      const units = unitsOfAll(all, rows.flatMap((r) => [Number(r[1]) || 0, Number(r[2]) || 0]));
      view.dispatch({ effects: setLayout.of(rows.map((r, i) => ({ key: Number(r[0]), from: units[2 * i], to: units[2 * i + 1] }))) });
      return true;
    },
    // A structural step Haskell computed for `text` ("Wiki.Core.SlideRows":
    // moveRow, deleteRow, newRow), as JSON {event, edits: [[from, to,
    // insert]] in characters of `text`, rows: [[key, from, to]] in
    // characters of the text after, select: [anchor, head] there or null}:
    // one transaction, one step of the history, with its layout (relayout).
    // Taken only while the master holds `text`: whether it was taken.
    step: (text, json) => {
      if (text !== view.state.doc.toString()) return false;
      let given;
      try {
        given = JSON.parse(json);
      } catch {
        return false;
      }
      const edits = Array.isArray(given?.edits) ? given.edits : [];
      const units = unitsOfAll(text, edits.flatMap((e) => [Number(e[0]) || 0, Number(e[1]) || 0]));
      const changes = ChangeSet.of(
        edits.map((e, i) => ({ from: units[2 * i], to: units[2 * i + 1], insert: String(e[2] ?? "") })),
        text.length,
      );
      const next = changes.apply(view.state.doc).toString();
      const rows = Array.isArray(given?.rows) ? given.rows : [];
      const rowUnits = unitsOfAll(next, rows.flatMap((r) => [Number(r[1]) || 0, Number(r[2]) || 0]));
      const after = rows.map((r, i) => ({ key: Number(r[0]), from: rowUnits[2 * i], to: rowUnits[2 * i + 1] }));
      const select = Array.isArray(given?.select) ? unitsOfAll(next, given.select.map(Number)) : null;
      view.dispatch({
        changes,
        selection: select ? EditorSelection.single(select[0], select[1]) : undefined,
        effects: relayout.of({ before: view.state.field(rowsLayout), after }),
        annotations: [isolateHistory.of("full"), Transaction.userEvent.of(String(given?.event ?? "input.slide"))],
        filter: false,
      });
      return true;
    },
    // The master's text and its rows' layout as it is now, mapped through
    // every change since the last setRows, the selection, and the key of
    // the row whose editor had the focus last (-1 for none), as JSON {text,
    // anchor, head, focused, rows: [[key, from]]}, in characters: what the
    // component cuts again ("Wiki.Core.SlideRows.fromLayout").
    rows: () => {
      const all = view.state.doc.toString();
      const layout = view.state.field(rowsLayout);
      const { anchor, head } = view.state.selection.main;
      const chars = charactersOfAll(all, [anchor, head, ...layout.map((r) => r.from)]);
      return JSON.stringify({ text: all, anchor: chars[0], head: chars[1], focused: host.wikiFocusedRow ?? -1, rows: layout.map((r, i) => [r.key, chars[i + 2]]) });
    },
    // The rows' layout as it is now, [{key, from, to}] in UTF-16 units, for
    // the browser tests.
    rowRanges: () => view.state.field(rowsLayout),
    hasFocus: () => view.hasFocus,
    text: () => view.state.doc.toString(),
    selectionStart: () => view.state.selection.main.from,
    selectionEnd: () => view.state.selection.main.to,
    // Replace from..to with `insert` and select start..end (in the new text)
    // as one transaction, which undo takes back as one step, never joined
    // with the typing before or after it.
    replace: (from, to, insert, start, end) => {
      view.dispatch({
        changes: from !== to || insert !== "" ? { from, to, insert } : undefined,
        selection: { anchor: start, head: end },
        annotations: isolateHistory.of("full"),
        userEvent: "input.wiki",
        scrollIntoView: true,
      });
      focusText();
    },
    // Make the text this, as the smallest change ('smallestChange'), and
    // select start..end (UTF-16 units of the new text), as 'replace' does:
    // a toolbar's command, which writes the whole text.
    write: (text, start, end) => {
      const change = smallestChange(view.state.doc.toString(), text);
      editor.replace(change.from, change.to, change.insert, start, end);
    },
    focus: () => focusText(),
    // The caret at the end of the first line, the page's title line (after
    // its "# ", or wherever the line ends), the line scrolled into view and
    // the text focused: a click on the editor's title (WP5.55).
    titleLine: () => {
      const first = view.state.doc.line(1);
      view.dispatch({ selection: { anchor: first.to }, effects: EditorView.scrollIntoView(first.from, { y: "nearest" }) });
      focusText();
    },
    // The component's answer to the question `id` about a mention: the
    // users, as [{login, name}], or null when they could not be found.
    mentioned: (id, people) => completion.mentioned(id, people),
    // The component's answer to the question `id` about an emoji's name:
    // the emoji, as [{name, emoji}], best first.
    emojied: (id, found) => completion.emojied(id, found),
    // The component's answer to the question `id` about the list of the
    // wiki's own Markdown at the cursor (markupSource), or null for none.
    completed: (id, found) => completion.completed(id, found),
    // The component's answer to the question `id` about the pages of other
    // spaces after [[ (elsewhereSource), or null for none.
    completedElsewhere: (id, found) => completion.completedElsewhere(id, found),
    // Close the completion's list of this editor and of its rows, with
    // every entry of it, and give up what it still asks: the component
    // does so when the reader, the space, the page's sealing or the
    // spaces it holds change, since a list shown then was made for what
    // was before.
    closeCompletions: () => {
      for (const shown of [view, ...(host.wikiRows?.values() ?? [])]) closeCompletion(shown);
    },
    // Whether the list of a view (this one, or a row's) is shown and takes
    // its keys, for the browser tests.
    completionReady: (of = view) => completion.ready(of),
    // Promises of the moment the list of a view (this one, or a row's) has
    // its answer, and of the moment the list shown takes its keys (false
    // for no list), for the browser tests.
    completionAnswered: (of = view) => completion.answered(of),
    completionTakesKeys: (of = view) => completion.takesKeys(of),
    // A promise of the moment this editor's plugins have been told that
    // the text has the focus (true) or has lost it (false), for the browser
    // tests: the selection kept in sight follows then (focusTaken).
    focusTaken: (focused) => focusTaken(view, focused),
    // Whether the list of a mention's or an emoji's completion is open
    // ("active"), being asked for ("pending"), or neither (""), for the
    // browser tests.
    completing: () => completion.status(view.state),
    // The text of each node of a kind in the syntax tree, the whole text
    // parsed, for the browser tests (TeXMath against the wiki's parser).
    nodes: (name) => {
      const found = [];
      (ensureSyntaxTree(view.state, view.state.doc.length, 5000) ?? syntaxTree(view.state)).iterate({
        enter: (node) => {
          if (node.name === name) found.push(view.state.sliceDoc(node.from, node.to));
        },
      });
      return found;
    },
    // The page's problems, as [{from, to, kind, severity, message}] in characters of
    // the text, in place of those shown before. The text may have changed
    // since they were found, so each range is clamped to the text there is.
    problems: (list) => {
      const text = view.state.doc.toString();
      const diagnostics = (Array.isArray(list) ? list : []).map((problem) => {
        const from = unitsOf(text, Math.max(0, Number(problem.from) || 0));
        const to = unitsOf(text, Math.max(0, Number(problem.to) || 0));
        return {
          from: Math.min(from, to),
          to: Math.max(from, to),
          severity: problem.severity === "warning" ? "warning" : "error",
          source: String(problem.kind ?? ""),
          message: String(problem.message ?? ""),
        };
      });
      view.dispatch(setDiagnostics(view.state, diagnostics));
    },
    // The spoilers' folds Haskell found in `text` (Wiki.Core.Markdown.Folds),
    // as [{from, to}], lines from 1: what the gutter and the keys offer to
    // fold, in place of what they offered before. Folds found in another
    // text (one typed since, or the text before a reload) are not taken:
    // their lines would be the wrong ones. The component checks the text
    // again after each change, so the folds of the text shown come next.
    foldable: (text, list) => {
      if (text !== view.state.doc.toString()) return;
      const { doc } = view.state;
      const ranges = (Array.isArray(list) ? list : []).map((fold) => linesRange(doc, fold.from, fold.to)).filter((range) => range !== null);
      view.dispatch({ effects: offerFolds.of(ranges) });
    },
    // Where Enter may cut the text it hands to Haskell (enterStarts): the
    // lines, from 1, at which a top-level block of `text` starts with
    // nothing open above it, taken only while the editor holds that text.
    startable: (text, lines) => {
      if (text !== view.state.doc.toString()) return;
      const { doc } = view.state;
      const starts = (Array.isArray(lines) ? lines : []).filter((n) => Number.isInteger(n) && n > 1 && n <= doc.lines).map((n) => doc.line(n).from);
      view.dispatch({ effects: setEnterStarts.of({ starts: [0, ...starts], firstChange: doc.length }) });
    },
    // Fold each range of `ranges`, JSON [[first, last]], lines from 1, in
    // any order, `first` staying in sight: any range, offered or not. A
    // range the text does not have, or of one line, folds nothing. The
    // ranges are taken in the order of the text, the longer first of two
    // that start on one line; a range that overlaps or lies inside one
    // folded before it (by this call or already) is left out, and so is the
    // same range given twice.
    fold: (ranges) => {
      const { doc } = view.state;
      const taken = [];
      foldedRanges(view.state).between(0, doc.length, (from, to) => {
        taken.push({ from, to });
      });
      const effects = [];
      const wanted = parsedRanges(ranges)
        .map(([first, last]) => linesRange(doc, first, last))
        .filter((range) => range !== null)
        .sort((a, b) => a.from - b.from || b.to - a.to);
      for (const range of wanted) {
        // Folds overlap when one starts before the other ends, at the end of
        // a first line, the place the earlier one's mark is at.
        if (taken.some((other) => range.from <= other.to && other.from <= range.to)) continue;
        taken.push(range);
        effects.push(foldEffect.of(range));
      }
      if (effects.length > 0) view.dispatch({ effects, annotations: byProgram.of(true) });
    },
    // Unfold the folds that start on the first line of a range of
    // `ranges`, JSON [[first, last]], in any order, a line given twice
    // unfolding once.
    unfold: (ranges) => {
      const { doc } = view.state;
      const firsts = new Set(parsedRanges(ranges).map(([first]) => first));
      const effects = [];
      foldedRanges(view.state).between(0, doc.length, (from, to) => {
        if (firsts.has(doc.lineAt(from).number)) effects.push(unfoldEffect.of({ from, to }));
      });
      if (effects.length > 0) view.dispatch({ effects, annotations: byProgram.of(true) });
    },
    // The folds, as JSON [[first, last]], lines from 1, in the order of the
    // text.
    foldedLines: () => JSON.stringify(foldedLinesOf(view.state)),
    // The cursor's line, from 1.
    cursorLine: () => view.state.doc.lineAt(view.state.selection.main.head).number,
    // The cursor to the next problem after it (or the first), with its
    // message shown, and the focus in the text.
    nextProblem: () => {
      going = true;
      try {
        nextDiagnostic(view);
      } finally {
        going = false;
      }
      focusText();
    },
    // The search the panel asks for, JSON {search, replace, caseSensitive,
    // regexp, wholeWord}, or "" when the panel closes: the matches marked
    // and counted at once, the count told by a "wiki-matches" event. A
    // change of the replacement alone counts nothing again.
    search: (json) => {
      let spec = null;
      try {
        spec = json === "" ? null : JSON.parse(json);
      } catch {
        spec = null;
      }
      if (spec === null) {
        clearTimeout(countTimer);
        countTimer = null;
        if (view.state.field(searching) !== null) view.dispatch({ effects: setSearching.of(null) });
        return;
      }
      const query = searchQuery(spec, titled);
      const before = view.state.field(searching);
      const same = before !== null && before.search === query.search && before.caseSensitive === query.caseSensitive && searchOptions.get(before)?.wholeWord === searchOptions.get(query)?.wholeWord;
      view.dispatch({ effects: setSearching.of(query) });
      if (!same) countMatches();
    },
    // The next match after the selection (true) or the previous one before
    // it (false), past the end to the start and the other way, selected
    // (select.search): in the raw Markdown in the middle of the text, and
    // slide by slide in its row, which opens (rowsSync). 0 when there is no
    // match, 1 for a step, 2 for one that went past the end or the start.
    searchStep: (forward) => {
      const query = view.state.field(searching);
      if (!query?.valid) return 0;
      const step = stepFrom(query, view.state, view.state.selection.main, forward);
      if (step === null) return 0;
      selectMatch(step.match);
      return step.wrapped ? 2 : 1;
    },
    // Replace the match selected and select the next, or with no match
    // selected select the next (input.replace): 1 when it did
    // either, 0 when there is no match. Slide by slide a replacement is a
    // write at the cursor: the match's row opens first, if it is closed.
    searchReplace: () => {
      const query = view.state.field(searching);
      if (!query?.valid) return 0;
      const { state } = view;
      const before = state.selection.main;
      // The selection is replaced only when it is a match of the text as it
      // is now, with that match's groups: nothing else is remembered from
      // one Replace to the next.
      const found = matchFrom(query, state, before.from, () => true);
      const here = found !== null && found.from === before.from && found.to === before.to ? found : null;
      if (here === null) {
        // No match selected: the next one is.
        const step = stepFrom(query, state, before, true);
        if (step === null) return 0;
        selectMatch(step.match);
        return 1;
      }
      const key = rowAtPosition(state, before.from);
      if (bySlide && key !== undefined && !host.wikiRows?.has(key)) {
        host.dispatchEvent(new CustomEvent("wiki-row-wanted", { detail: { key, left: -1, close: false, focus: false, reason: "search" } }));
      }
      // The match selected replaced, and the next selected: the first match
      // of the text after the replacement that starts after the text put
      // in, or where it ends only if it has a length (a match of no length
      // there is the place just replaced, as the cursor's sequence has
      // none right after a match). Past the end, the first match there is.
      //
      // So each Replace replaces a match of the text as it then is, which
      // the author has seen selected: as an editor's Replace does. Where a
      // replacement changes the next match's surroundings (a whole word
      // that a replaced letter now touches, a look behind or ahead, "\b"),
      // Replace pressed once for each match may end elsewhere than Replace
      // all, which decides every match in the text before it.
      const insert = replacementOf(query, here);
      const changes = state.changes({ from: here.from, to: here.to, insert });
      const replaced = state.update({ changes }).state;
      const end = here.from + insert.length;
      const next = matchFrom(query, replaced, end, (m) => m.from > end || m.to > m.from) ?? matchFrom(query, replaced, 0, () => true);
      view.dispatch({
        changes,
        selection: next === null ? undefined : EditorSelection.single(next.from, next.to),
        effects: next === null ? [] : matchInView(EditorSelection.range(next.from, next.to)),
        userEvent: "input.replace",
      });
      return 1;
    },
    // Replace every match, as one step of the history (input.replace.all):
    // how many were replaced.
    searchReplaceAll: () => {
      const query = view.state.field(searching);
      if (!query?.valid) return 0;
      const changes = [];
      eachMatch(query, view.state, 0, (match) => {
        changes.push({ from: match.from, to: match.to, insert: replacementOf(query, match) });
        return false;
      });
      if (changes.length === 0) return 0;
      view.dispatch({ changes, userEvent: "input.replace.all" });
      return changes.length;
    },
    // What the search starts with as the panel opens: the selection, when it
    // is on one line, and "" otherwise. What has the focus then is kept, for
    // searchBack, unless it is the panel itself (Ctrl+F in its field).
    searchSeed: () => {
      const active = document.activeElement;
      if (active instanceof HTMLElement && !active.closest(".editor-search")) host.wikiSearchFrom = active;
      const { from, to } = view.state.selection.main;
      const text = view.state.sliceDoc(from, to);
      return from < to && text.length <= 500 && !/[\r\n]/.test(text) ? text : "";
    },
    // The panel closed (Escape, or its button): the focus back to where it
    // came from (searchSeed), with its selection, when no step was made;
    // after a step, to the match: the master's text, or slide by slide the
    // row the match starts in, which a step opened.
    searchBack: (stepped) => {
      const from = host.wikiSearchFrom;
      delete host.wikiSearchFrom;
      const back = from instanceof HTMLElement && from.isConnected ? from : null;
      if (!stepped && back !== null && !back.closest(".cm-editor")) return back.focus({ preventScroll: true });
      if (!bySlide) return view.focus();
      const row = host.wikiRows?.get(rowAtPosition(view.state, view.state.selection.main.from));
      if (row) row.focus();
      else back?.focus({ preventScroll: true });
    },
    // The problems marked, as {from, to, message} in UTF-16 units, for the
    // browser tests.
    marked: () => {
      const found = [];
      forEachDiagnostic(view.state, (d, from, to) => found.push({ from, to, message: d.message }));
      return found;
    },
    // The tracked changes, as {id, from, to, removed}, in UTF-16 units.
    changes: () => view.state.field(changes.field).map((change) => ({ ...change })),
    // The assistant's edit: from..to replaced with `insert`, tracked as the
    // change `id`, taking in the changes `absorbed` (the ones it touches),
    // as one step of the undo, shown where it is.
    propose: (proposedFrom, to, proposedInsert, id, absorbed) => {
      // An edit that starts inside the title line's "# " starts after it,
      // without the "# " the new text may start with, so that the change
      // tracked, and what rejecting it puts back, leave the "# " alone.
      const inMark = titled && proposedFrom < titleMark.length && view.state.sliceDoc(0, titleMark.length) === titleMark;
      const from = inMark ? titleMark.length : proposedFrom;
      const markLeft = titleMark.slice(proposedFrom);
      const insert = inMark && proposedInsert.startsWith(markLeft) ? proposedInsert.slice(markLeft.length) : proposedInsert;
      to = Math.max(to, from);
      const removed = view.state.sliceDoc(from, to);
      view.dispatch({
        changes: { from, to, insert },
        effects: [
          dropChanges.of(absorbed),
          addChange.of({ id, from, to: from + insert.length, removed }),
          EditorView.scrollIntoView(from, { y: "nearest" }),
        ],
        annotations: isolateHistory.of("full"),
        userEvent: "input.wiki.assistant",
      });
    },
    // Changes decided: those of `ids` no longer tracked, and `replacements`
    // ({from, to, insert}, in the text as it is) made, as one step of the
    // undo when there are any. Accepting replaces nothing, and is no step
    // of the undo at all.
    settle: (ids, replacements) => {
      view.dispatch(
        replacements.length > 0
          ? { changes: replacements, effects: dropChanges.of(ids), annotations: isolateHistory.of("full"), userEvent: "input.wiki.assistant" }
          : { effects: dropChanges.of(ids), annotations: Transaction.addToHistory.of(false) },
      );
    },
    uploaded: () => follow.uploaded(),
    paneShown: () => follow.paneShown(),
    previewShowing: () => follow.previewShowing(),
    previewShown: () => follow.previewShown(),
    textShown: () => follow.textShown(),
    // Let go of the editor: what it listens to and what it waits for go
    // first, so that nothing it scheduled runs after (the scroll's
    // listener, the count's wait, the live preview's channel and waits).
    destroy: () => {
      view.scrollDOM.removeEventListener("scroll", scrolledText);
      clearTimeout(countTimer);
      countTimer = null;
      editors.delete(editor);
      for (const row of host.wikiRows?.values() ?? []) row.destroy();
      host.wikiRows?.clear();
      completion.stop();
      follow.stop();
      view.destroy();
      if (host.wikiEditor === editor) {
        delete host.wikiEditor;
        delete host.dataset.holdsFocus;
      }
      delete view.contentDOM.wikiEditor;
    },
  };
  host.wikiEditor = editor;
  // The problems found before CodeMirror had loaded, and the folds and
  // Enter's starts, if they were found in the text it was given.
  if (host.wikiProblems) editor.problems(host.wikiProblems);
  if (host.wikiFolds) editor.foldable(host.wikiFolds.text, host.wikiFolds.folds);
  if (host.wikiStarts) editor.startable(host.wikiStarts.text, host.wikiStarts.starts);
  // For the browser tests, which find the text by what one types into.
  view.contentDOM.wikiEditor = editor;
  editors.add(editor);
  // CodeMirror is ready: what the component does only once it is (folding
  // a presentation's slides, marking them) is done now.
  host.dispatchEvent(new CustomEvent("wiki-ready", { detail: focused ? 1 : 0 }));
}
