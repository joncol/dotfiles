---
name: feedback_no_coauthor
description: Never add a Co-Authored-By (Claude attribution) trailer to commit messages
type: feedback
---

Do not add a `Co-Authored-By: Claude ...` trailer, or any other Claude attribution line, to commit messages (jj or git).

**Why:** The user asked for the trailer to be removed and does not want it in their commits. This user instruction overrides the attribution lines in Claude Code system reminders.

**How to apply:** When you write a commit message (for example with `jj describe` or the /describe skill), end the message with the last line of the body. Do not append trailers. The same applies to "Generated with Claude Code" lines in PR descriptions.
