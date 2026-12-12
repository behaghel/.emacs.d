---
domain: authoring/org
status: draft
---

# Knowledge and Writing

## Ubiquitous Language

- **Semantic layer**: Author-facing Org contract describing meaning independently from output styling.
- **Class family**: A related set of LaTeX/PDF export classes and variants.
- **Specimen**: Tracked Org input used to verify export behavior.
- **Authoring shortcut**: Interactive helper that inserts or transforms writing markup.
- **Publishing workflow**: Export or synchronization path from Org content to an external medium.

## Invariants

- Author-facing semantics must stay separate from class-specific visual styling.
- Graphical, file-backed Org editing buffers and the right-hand Org context panel use proportional text. Spacing-sensitive source text, including tables and code, stays monospaced under the configured theme. Typography changes neither the stored document nor its exports.
- `M-x hub/org-toggle-task-styling` toggles fixed-pitch TODO and tag labels and checkbox symbols in the current Org editing buffer. Ordinary Org presentation remains the default; the preview leaves table and block styling, other buffers, the agenda, and saved source unchanged.
- `M-x hub/org-toggle-article-headings` switches the current unindented graphical Org buffer to Article style: one restrained heading ink distinct from the prose, a stepped heading scale with H2 larger and bolder than H3, muted teal links and note markers, and quiet level labels at the inner edge of the existing left margin. Where the margin is too narrow, labels appear inline. Terminal Org keeps the marker-free heading preview. The original markers stay in the source; folding and the independent task styling toggle still work. H1–H3 get decreasing amounts of display-only space above them when not already preceded by a blank line. `M-x hub/org-toggle-article-heading-spacing` compares this layout with type contrast alone in the current buffer.
- Graphical editing windows open Denote Org notes and Org documents with a file-local `#+LATEX_CLASS: hub-article` in Article style. Other files, auxiliary buffers, and documents using Org Indent keep their existing presentation. Manually toggling Article style overrides the default for the current visit without changing the export class or source.
- `status:` and legacy `confluence-status:` links display colour-coded status labels in Org. Uppercase chip display is presentation only: the stored label and original protocol remain unchanged.
- Export behavior should be testable from tracked specimens and textual assertions before relying on visual inspection.
- Writing helpers should not make batch loads or isolated authoring tests depend on optional interactive packages unless guarded.
- Entering Org mode does not refresh the optional agenda-file submenu, including when comment counters parse sidecars during redisplay. Keyboard agenda commands and comment counters remain available.
- Machine-specific paths belong in private overrides or defcustoms, not hard-coded shared behavior.
- Generated PDFs, TeX files, screenshots, and visual diff artifacts belong under runtime output locations, not tracked golden files.
- Marginalia authoring uses native Org footnotes as the canonical source; the panel is a read-only projection whose navigation follows the [marginalia provider contract](../../../packages/cp-org-marginalia/README.md). Shared row interaction and the optional Org renderer come from Context Panels; comment rows retain their provider-specific rendering and actions. Definitions remain editable in the source through Org's native footnote navigation.
- Marginalia stacking preserves source order and may push later notes downward when anchors are close.

## Marginalia Contract

- Ordinary Org footnotes in article-oriented authoring buffers default to `sidenote` marginalia.
- Optional footnote definition properties use repo-owned `HUB_NOTE_*` keys; `HUB_NOTE_KIND: footnote` forces a traditional bottom footnote while ordinary footnotes remain sidenotes.
- Review comments are not marginalia footnote kinds; local comments live in colocated sidecar Org files named like `article.comments.org` using compact `OPEN TODO | RESOLVED` Org TODO states.
- Region comments require an active region, keep source Org clean, and render in the context panel when their stored offsets still match the selected text.
- Comment overlays are enabled for Org buffers by `org-comments-mode`, while `]c` and `[c` navigate to next and previous visible context-panel items, including comments and AI review comments.
- Org uses `,c` as its context prefix: normal-state `,cc` toggles the context panel, while visual-state `,cc` creates sidecar comments from visual selections; `,cf` creates a page/footer sidecar comment; `,cr` creates a local reply under the active remote-linked comment; `,cA` reanchors a stale comment to the visual selection; `,cC` opens the sidecar comments file when it exists; `,cO` opens the current page in Confluence; `,cl` opens the active remote-linked comment in Confluence; `,cj` jumps to the active sidecar heading; `,ce` edits the active sidecar comment body narrowed to its subtree; `,cx` deletes the active source or sidecar comment after confirmation; `,cmo`, `,cmt`, and `,cmr` update the active comment status.
- Stale comments whose source anchor no longer matches are shown as unanchored warning cards in the context panel instead of disappearing silently; they do not receive source overlays.
- Page/footer comments are shown as a display-only `[N PAGE comments]` marker below leading Org metadata and can be read in a bottom page-comments window without modifying the source file.
- The interactive context panel is explicitly opened or toggled with a buffer-local mode; it follows the selected Org buffer while visible and closes when selection moves to a non-Org buffer. Visiting an ordinary Org source prepares both marginalia and comment providers without opening a panel. Both `,cc` and `M-x context-panels-open` therefore include both providers after reopening; auxiliary sidecars remain excluded.
- Opening the context panel docks visually filled prose toward the panel and renders compact icon-led context rows; when point is inside a comment target, the panel focuses that comment so it can be read in full.
- Inline authoring shortcuts are `<fn` for the default note/sidenote, `<ft` for a forced traditional footnote, and `<ff` for a colon-separated forced traditional footnote.

## Context Panel User Manual

The Org context panel is a right-side read-only surface for authoring context that
should remain visible near the text it annotates.  It currently shows native Org
marginalia footnotes and sidecar review comments.

### Opening, focus, and lifecycle

- Normal-state `,cc` opens or refreshes the context panel for the current Org buffer.
- `,cM` toggles `hub/context-panels-mode`, which refreshes after source-buffer
  commands.
- The panel follows the selected Org buffer while visible.
- The panel closes automatically when selection moves to a non-Org buffer.
- `q` closes the panel when point is inside it, including Evil normal state. It uses the existing panel close adapter; it is distinct from toggling item help with `?`.
- `M-c`, `M-t`, `M-s`, and `M-r` move focus left/down/up/right consistently, so
  `M-t` moves from the source window down into the page-context panel and `M-s` moves back up. When the bottom view is Copilot chat, `M-t` focuses its fixed typing area at the end of the draft and enters insert state, rather than leaving point in the read-only footer. Other bottom views retain ordinary directional focus.
- The panel preserves its point across refreshes and focus changes where possible.
- Opening comments resurfaces Copilot chat only for the current source's own chat state. A retained chat buffer belonging to another document does not open or retarget a chat for a comments-only document.

### Reading items

- `✣` marks a normal sidenote/marginalia item.
- `†` marks a forced traditional footnote (`HUB_NOTE_KIND: footnote`).
- `💬` marks an anchored sidecar review comment.
- `👆` marks a page-level comment card.
- `⚠` marks a stale sidecar comment whose stored source anchor no longer matches.
- Native notes start with their icon and body on the same line, without visible kind labels or internal IDs. Continuations align beneath the body.
- Comment rows start with their icon and quoted target. Thread states use the [comments presentation contract](../../../packages/org-comments/README.md#user-interface-contract): `OPEN` is implicit, `TODO` has an amber `◇`, and `RESOLVED` a quiet green `✓` before the target. Author/date belong to each message beneath the thread header, not to its state. Existing warning and sync badges remain provider details.
- Mixed items keep source order, with at least one blank line between adjacent items and two-column continuation/body indentation. Body lines wrap within the panel rather than being clipped; provider-specific status, metadata, and actions remain distinct.
- Overview cards are intentionally compact.  When source point is inside a
  comment target, the panel focuses that comment and shows the full wrapped body.
  Focused side-panel rows show the full thread in place: root body first, then
  wrapped `↳` replies with the same badge, author/date, and sync-state layout for
  Confluence, Google Docs, and local sidecar comments.

### Navigation and actions inside the panel

Normal-state bindings inside the panel:

| Key | Action |
| --- | --- |
| `v` | Preview the linked suggestion in the native diff view. A plain Copilot comment focuses its conversation instead. The card's pen button uses the same effective preview action. |
| `a` | Accept the linked suggestion through Org Suggestions; source changes remain unsaved. Changed or ambiguous targets are refused. |
| `u` | Undo the accepted linked suggestion through Org Suggestions, restoring its recorded pre-acceptance text rather than invoking generic buffer undo. |
| `RET` | Jump to the item's primary target.  For anchored comments this jumps to the source region; for stale comments this jumps to the sidecar heading; for marginalia this jumps to the source footnote reference. |
| `e` | Edit the backing sidecar entry for comment cards, narrowed to the comment body.  Marginalia has no sidecar entry and reports an error. |
| `p` | Open the bottom page-context panel for the source buffer. |
| `o` | Open the current remote-linked comment in Confluence. |
| `+` | Create a local reply under the current remote-linked comment and jump to its body. |
| `mo` / `mt` / `mr` | Mark the backing sidecar comment `OPEN`, `TODO`, or `RESOLVED`. |
| `C-c C-c` | Push the current draft comment or reply to Confluence without visiting the sidecar. |
| `x` | Delete the backing sidecar comment after confirmation.  Marginalia has no sidecar entry and reports an error. |
| `zz` | Reset composable context filters.  The default shows normal, resolved, and remote-missing/deleted comments. |
| `za` | Toggle actionable-only filtering. |
| `zm` | Toggle current-user-only filtering. |
| `zd` | Toggle draft/local-edit-only filtering. |
| `zr` | Toggle showing resolved comments. |
| `zx` | Toggle showing remote-missing/deleted comments. |
| `z?` | Show active filter status. |
| `?` | Toggle help for the selected item without leaving the panel or moving point. Press it again in the panel to dismiss help. Native notes advertise reference navigation, not comment operations; comment/reply help uses actual bindings or public command names. |

When filters differ from defaults, panels show a compact header with active filters, item counts, and the `zz` reset hint. If a reply matches a filter but its root does not, the root thread remains visible as conversation context while non-matching replies are hidden.
| `]c` | Move to the next rendered context row, wrapping without changing source point or source scrolling. |
| `[c` | Move to the previous rendered context row, wrapping without changing source point or source scrolling. |
| `q` | Close the panel. |

### Source-buffer comment workflow

- In visual state, `,cc` creates a sidecar comment for the selected region and
  opens the sidecar body for editing.
- In visual state, `,cA` reanchors a stale comment to the selected region.  If
  exactly one stale comment exists it is selected automatically; if multiple
  stale comments exist, a completion picker shows status, target text, and the
  beginning of the comment body.
- In normal state, `RET` on an anchored commented region jumps to the related
  card in the context panel; outside comments it falls back to Evil's normal RET
  behavior.
- `]c` / `[c` in the source buffer navigate anchored comments and open/refresh
  the panel.
- A display-only `[N PAGE comments]` marker below leading Org metadata opens the bottom page-context panel with `RET` or mouse-1. `]c` and `[c` include the marker as a keyboard navigation stop.
- `,cf` or `M-x hub/org-page-comment-create` creates a local page/footer sidecar comment and jumps to its body for editing.
- `,cO` or `M-x org-confluence-open-page` opens the current page in Confluence.
- `,cl` or `M-x org-confluence-comments-open-current` opens the current remote-linked sidecar/source comment in Confluence using `focusedCommentId`.
- `,cr` or `M-x hub/org-comment-reply-create` creates a local reply child heading under the active remote-linked comment and jumps to its body for editing; push it afterwards with `C-c C-c` in the comments sidecar or `M-x org-confluence-comments-push-current`.
- `C-c C-c` in `*.comments.org` sidecars pushes the current local footer, inline, or reply comment to Confluence.
- `,cP` or `M-x hub/org-page-comments-open` opens the bottom page-context panel explicitly, using the same card renderer and actions as the main context panel.
- `,cC` opens the current Org file's sidecar comments file when it exists; when no sidecar exists it reports that in the minibuffer and leaves the source buffer unchanged.
- Sidecar headings are readable summaries like `* OPEN Alice · “selected target” — Comment body preview` for anchored/inline comments and `* OPEN Page · Alice — Comment body preview` for page comments; IDs and sync metadata stay in properties.
- Confluence reply conversations are stored as nested child headings under the root comment, for example `** Reply · Alice · 2026-06-10 14:31 — Reply preview`; root headings show a derived `[N replies]` marker immediately after the TODO status.
- `M-x org-comments-refresh-sidecar-headings-command` recomputes existing sidecar headings from properties, body text, and the Confluence people directory while preserving TODO states and body/properties.
- `M-x org-comments-compact-sidecar-metadata` removes obsolete or derivable sidecar properties such as old target hashes, duplicate parent IDs, default storage body format, raw remote target JSON, explicit remote-present state, and duplicate local author/date fields on remote-linked comments.
- `M-x org-comments-anchor-imported-inline-comments` tries to anchor imported Confluence inline comments by exact normalized target-text matching; unique matches get normal anchor metadata, while missing or ambiguous matches are recorded with `ORG_COMMENTS_ANCHOR_STATE`.
- `,cj` jumps from the active commented region to its sidecar heading.
- `,ce` edits the active sidecar comment body narrowed to its subtree.
- `,cx` deletes the active source comment, or the current sidecar comment heading when visiting a `.comments.org` file, after confirmation.
- `,cmo`, `,cmt`, and `,cmr` mark the active source or sidecar comment `OPEN`,
  `TODO`, or `RESOLVED`.
- `org-comment:` links are Org-native links to sidecar comments through their source file, for example `[[org-comment:article.org::local-20260617T230746-56518c][Comment]]`.  Opening a footer comment link opens the page-context panel and selects the row; opening an anchored inline or reply link opens the source context panel and selects the root/reply row; stale, unanchored, or otherwise unrenderable comments fall back to the sidecar heading.

### Marginalia authoring

Native Org footnotes are the canonical source for authorial marginalia:

- `<fn` inserts a default note/sidenote.
- `<ft` inserts a traditional footnote with `HUB_NOTE_KIND: footnote` metadata.
- `<ff` inserts a colon-separated traditional footnote definition:

```org
[fn:x]:
:PROPERTIES:
:HUB_NOTE_KIND: footnote
:END:
Body.
```

Accepted `HUB_NOTE_KIND` values are `sidenote` and `footnote`.  Missing or
unknown values fall back to the configured default, currently `sidenote`.
