# Shared human-in-the-loop feature development skill

Edit `human-in-the-loop-feature-dev/SKILL.md` here. Agent-specific installations
are symlinks. This skill replaces `helix`, `loop-plan`, `loop-execute`, and
`checkpoint-gates` while accepting existing LOOP handoffs.
OpenCode's slash-command wrappers are in `commands/` and contain no workflow rules.

From the dotfiles checkout:

```sh
python3 skills/install.py
python3 skills/install.py --check
```

The installer links the skill into `~/.agents/skills` (read by AA),
`~/.codex/skills`, `~/.claude/skills`, `~/.config/opencode/skills`, and
`~/.config/poolside/skills`. It also preserves `~/.config/agent-skills` as
compatibility links and installs the OpenCode command links.

Re-running is idempotent. Existing files, directories, and replaced symlinks are
moved to the printed directory under `~/.local/state/feature-dev-skills/backups`, keeping
their paths relative to home. Backups remain outside skill discovery. To restore
one, remove only its corresponding installed symlink and move the saved entry
back to its original path. The installer also backs up and removes predecessor
links when they point to this checkout's retired skills or command wrappers.
Custom legacy files and links to other sources are preserved. Other skills are
not managed by this installer. Earlier backups under `loop-skills` and
`helix-skills` remain intact.

Use `$human-in-the-loop-feature-dev` in Codex or `/human-in-the-loop-feature-dev`
in OpenCode to plan, execute, hand off, or resume work. The discovery description
also covers incremental feature development with human review and portable handoffs.
The workflow uses small checkpoints, reference-derived behavior tests, matched
visual comparisons, two isolated code reviewers, engineer feedback, and checkpoint
commits. Engineer approval is the default; existing authorization to run a batch
autonomously carries forward without repeated confirmations. A plan-only request
produces a proposal without implementation.

When transferring work to another agent or machine, ask the agent for a portable
Markdown handoff. It captures intent, decisions, authorization, current work and
review state, remaining work, and the relevant code revision. Include owned
uncommitted changes and essential local evidence when moving to another checkout.
The receiving agent can continue from the snapshot and repository without the
original conversation or this skill installed. Existing LOOP handoffs remain
supported. There is no required running ledger or per-checkpoint file update;
a small checkpoint journal is optional for long runs.

Already running conversations can retain older instructions in their context;
installation checks establish disk state only. The skill supplies instructions,
not executable enforcement hooks.
