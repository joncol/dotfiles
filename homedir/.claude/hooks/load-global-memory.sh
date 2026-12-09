#!/usr/bin/env bash
# SessionStart hook: print the global memory files, so that Claude has every
# rule in context from the first message. The index line alone does not
# always give the full rule. Claude Code adds the stdout of a SessionStart
# hook to the context.

dir="$HOME/.claude/memory"
[ -d "$dir" ] || exit 0

echo "# Global memory (~/.claude/memory/)"
echo
echo "These are the user's global rules. Apply them in this session."

for f in "$dir/MEMORY.md" "$dir"/*.md; do
  [ -f "$f" ] || continue
  # MEMORY.md matches the glob too. Print it only once, first.
  if [ "$f" = "$dir/MEMORY.md" ] && [ -n "$index_done" ]; then
    continue
  fi
  [ "$f" = "$dir/MEMORY.md" ] && index_done=1
  echo
  echo "## ${f#"$HOME"/}"
  echo
  cat "$f"
done
