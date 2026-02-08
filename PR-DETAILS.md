## Overview
This pull request introduces two focused Clarity contracts to help postpone “tab bankruptcy” responsibly by tracking long-lived browser tabs and dormant blog drafts.

## What’s included
- `contracts/stackoverflow-tab-archaeology.clar`: Manage StackOverflow tabs with statuses (open/postponed/resolved/archived), per-sender ownership, and postponement metadata (reason, deadline, count).
- `contracts/blog-post-draft-limbo-tracker.clar`: Track blog drafts (draft/review/published/abandoned), bump activity timestamps, and compute a simple “limbo score.”
- Updated `Clarinet.toml`, scaffolding from Clarinet.

## Design highlights
- No cross-contract calls or traits to keep behavior simple and auditable.
- Per-sender ownership: only the creator can mutate their entries.
- Bounded strings for predictable storage sizes.
- Minimal, explicit status enums via `uint`.

## How to validate
- Run `clarinet check` to validate contract syntax.
- Optional: add tests under `tests/` and run `npm test`.

## Future work (non-blocking)
- Add pagination-friendly views for large personal datasets.
- Optional soft-delete for draft entries.
- Expand “limbo score” heuristics.
