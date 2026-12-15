---
name: feedback_no_jj_new
description: Never run `jj new`; the user makes new commits themselves, so a new task continues in the current commit
type: feedback
---

Do not run `jj new` (or `jj commit`, which also starts a new commit). When
the user gives a new task, make the changes in the current working-copy
commit (`@`), whatever it holds and even if it is already described.

**Why:** The user manages their commits themselves: they make the new commit
when they want one, and they squash and split commits as they see fit. In
2026-12, Claude ran `jj new` on top of a described commit before a task, and
the user then squashed the result back into that commit and asked for this
rule.

**How to apply:**
- Start each task in `@` as it is. Do not check whether `@` is empty or
  described to decide whether to make a new commit.
- Still check `jj log` before `/describe`, as the user may have squashed,
  split or made a new commit in the meantime.
- If a task's changes clearly do not belong with what `@` already holds,
  say so when you report, and let the user split or move them.
