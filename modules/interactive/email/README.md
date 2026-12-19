---
domain: personal-apps/email
status: draft
---

# Email Productivity

## Ubiquitous Language

- **Context**: Mail account or identity selected for reading and composing.
- **Dashboard sidebar**: Email-oriented Org/sidebar UI shown alongside mail workflows.
- **Noise rule**: Local rule for reducing low-value mail visibility.
- **Headers view**: mu4e listing buffer used for search and triage.
- **Compose flow**: Message creation/reply path, including Org-based HTML mail behavior.

## Invariants

- mu4e may be provided by the external environment and should not be installed by `straight.el`.
- Email behavior must tolerate CI or machines where `mu`/mu4e are absent via explicit stubs or guarded loading.
- Mail account details and machine-specific values must not be committed as shared configuration.
- Email keybindings must conform to the established Evil and Bépo-aware interaction model.
- Dashboard/sidebar behavior is user-facing and must not disappear as a side effect of performance work.

## Conversation copies

Inbox and Archive bookmarks, All inboxes and direct Inbox, Archive and Sent
maildir jumps share the same mailbox definitions. In threaded views with
related messages and duplicate suppression enabled, each account and Message-ID
occupies one row. The first occurrence sets the thread position. Prefer a
non-trashed copy in the requested folder, then other active folders, then history
or recovered copies, then Trash. Keep the first equally ranked document and
use its actual document ID for actions. A lone trashed message stays visible;
rows without a reliable identity remain separate.

The result limit counts rows, not copies. Later batches can improve an existing
row. Selection never changes stored mail. Explicit Trash searches, unrelated
queries and views that show duplicates retain native mu4e behavior.

## Reversible Trash

Executing `d` moves the selected file into its own account's Trash, read and
unflagged, without setting the Maildir deleted flag. The move gives the file
a new basename so the Trash channel can assign its own UID. It does not
rename history copies. One local index refresh follows the batch. No expunge
or permanent removal is requested. This is not a storage reclamation tool.

While the locally marked Trash file exists, ordinary duplicate-suppressed
mu4e results hide that account's copies of its Message-ID. A restored live
Inbox row remains visible. Direct Trash, history and recovered folder searches
and duplicate inspection remain available. Provider-only deletions create no
local marker and do not hide the historical record. This display rule does
not change raw mu queries or Herbert's index.

Destructive marks (including `D`, move, spam and refile) cannot target Work
history or recovered copies. A mixed batch containing a protected action is
rejected before execution. `D` elsewhere still means local file removal.

## Integration Notes

Email conforms to the interactive experience domain and consumes shared helpers.  Runtime code may need to locate external mu4e paths, but that probing should be explicit and measured when performance is under review.
