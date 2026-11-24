#!/bin/bash
# Link each la-casa skill into ~/.claude/skills so Claude Code discovers it.
#
# Claude Code only loads personal skills from ~/.claude/skills/<name>/SKILL.md (one level deep, no
# search-path setting), but each <name> entry may be a symlink to a skill directory elsewhere. This
# script keeps one symlink per skill in la-casa/claude/skills, so la-casa stays the only copy and the
# skills keep their bare names (/wt-desks). ~/.claude/skills itself cannot be a symlink: claude.ai skill
# sync downloads into ~/.claude/skills/synced/.
#
# Run from a SessionStart hook in ~/.claude/settings.json:
#
#   "hooks": {
#     "SessionStart": [
#       {
#         "matcher": "startup",
#         "hooks": [{ "type": "command", "command": "bash \"$HOME/la-casa/claude/hooks/link-skills.sh\"" }]
#       }
#     ]
#   }
#
# A skill added mid-session appears after a re-run of this script and /reload-skills.
#
# Alternative (not used): install la-casa as a local plugin. Add two files:
#
#   la-casa/claude/.claude-plugin/plugin.json
#     { "name": "la-casa", "description": "Personal skills and commands" }
#
#   la-casa/claude/.claude-plugin/marketplace.json
#     { "name": "la-casa", "owner": { "name": "<owner>" },
#       "plugins": [{ "name": "la-casa", "source": "./", "description": "Personal skills and commands" }] }
#
# then install once with:
#
#   claude plugin marketplace add ~/la-casa/claude
#   claude plugin install la-casa@la-casa
#
# A local marketplace loads in place, so edits apply at the next session or after /reload-plugins.
# Not chosen because:
#   - Plugin skills are namespaced: /wt-desks becomes /la-casa:wt-desks, and skill text that refers to
#     another skill by its bare name (e.g. human-signed-git) needs updating.
#   - A plugin also loads its commands/ directory, duplicating the ~/.claude/commands symlink as
#     /la-casa:<command>.
#   - "source": "./" (the marketplace root as its own plugin) is not confirmed by the docs; the
#     documented layout puts each plugin in its own subdirectory, e.g. "./plugins/la-casa".
# Docs: https://code.claude.com/docs/en/skills.md, https://code.claude.com/docs/en/plugins/create-marketplace.md

src="$HOME/la-casa/claude/skills"
dst="$HOME/.claude/skills"

mkdir -p "$dst"

for dir in "$src"/*/; do
    [ -f "$dir/SKILL.md" ] || continue
    name=$(basename "$dir")
    # Never replace an existing entry, such as synced/ or a hand-made skill.
    [ -e "$dst/$name" ] || [ -L "$dst/$name" ] || ln -s "${dir%/}" "$dst/$name"
done

# Remove links left behind by la-casa skills that were deleted or renamed.
for link in "$dst"/*; do
    [ -L "$link" ] && [ ! -e "$link" ] && [[ "$(readlink "$link")" == "$src"/* ]] && rm "$link"
done

exit 0
