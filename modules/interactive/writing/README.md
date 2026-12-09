---
domain: authoring/prose
status: draft
---

# Interactive Writing

## Ubiquitous Language

- **Prose workflow**: Editing behavior for natural-language text, including wrapping, spell checking, readability, and focused writing modes.
- **Snippet**: A reusable expansion template managed by yasnippet.
- **Template**: An auto-insert skeleton for new writing-oriented files.
- **Markup mode**: A text authoring mode such as Markdown or AsciiDoc configured for writing and preview/export ergonomics.

## Invariants

- Writing configuration belongs to the knowledge-writing domain, not the generic editing foundation.
- Snippets and auto-insert templates must keep their assets under the configured snippet/template directories.
- Prose and markup bindings should conform to the shared Evil leader semantics.
- Automatic writing setup may adjust buffer-local typography and wrapping, but must not change frame state such as fullscreen.
- `hub/prose-symbols-mode` expands ASCII shorthand to literal Unicode with `M-+` or `C-c u`: one token immediately before point, or all complete tokens in the active contiguous region. One undo restores the entire expansion. Org enables it for prose and heading text, not literal markup, source blocks, tables, links, or document metadata. Expansion is explicit and undoable; saved text, copying, and export carry the same symbol. The mode is buffer-local and can be toggled in other writing buffers.
- Writing modules are interactive-only and must not be exposed in ordinary batch loads.
