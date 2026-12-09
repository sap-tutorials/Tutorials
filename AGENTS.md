# AGENTS.md — SAP Tutorials Repository

This repository holds official SAP developer tutorial source Markdown published to
[developers.sap.com](https://developers.sap.com) by the `sap-tutorials/tutorials-ims` platform.

AI coding agents (Claude Code, OpenCode, Cursor, GitHub Copilot, Codex) working in this
repository should follow the rules below and load the specialized skills in `.claude/skills/`.

## Installed Authoring Skills (`.claude/skills/`)

| Skill | When to use |
|---|---|
| [`sap-tutorial-author`](.claude/skills/sap-tutorial-author/SKILL.md) | Writing a new tutorial, converting plain Markdown to platform directives (`:ui`, `:menu`, `:kbd`, `:icon`, `:ask`, callouts, `console`/`tree`/diff fences, `:::walkthrough`, `:::figure`, `::compare`, smart links, variables/placeholders), validating frontmatter tags, or running pre-PR lint checks. |
| [`sap-tutorial-branching`](.claude/skills/sap-tutorial-branching/SKILL.md) | Adding OS-conditional blocks (`Windows`/`macOS`/`Linux`/`BAS`), synced option tabs (`sync=runtime\|account\|ide`), in-tutorial branch groups (`[BRANCH_BEGIN ...]`), or step skip-runs (`skipIf`). |
| [`sap-tutorial-freshness-upgrade`](.claude/skills/sap-tutorial-freshness-upgrade/SKILL.md) | Auditing or updating tutorials for deprecated CLI flags (`cf` v8, `@sap/cds` 7–10, `npm`), CAP 10 breaking changes, `testedWith` frontmatter, and the 27 approved Tranche 1 & 2 SAP product/service name changes. |

## Repository Conventions & Guardrails

1. **File layout:**
   - Each tutorial lives at `tutorials/<slug>/<slug>.md` (or `tutorials/<slug>.md`) with its images in `tutorials/<slug>/`.
   - The filename (without `.md`) is the canonical **slug** (`/tutorials/<slug>`). Slugs MUST be lowercase (`[a-z0-9-]`) and unique across the `sap-tutorials` org.
   - Reference images using **relative paths** (`![alt](001-step.png)`), never raw `https://github.com/...` URLs.
2. **Never commit `rules.vr` to this public repository:**
   - Quiz validation files (`rules.vr`), reference answers, and AI grading specs belong exclusively in the private companion repository (`sap-tutorials/<repo>-Contribution/tutorials/<slug>/rules.vr`).
3. **Branch protection — always open a PR:**
   - Direct pushes to the default branch (`main`/`master`) are blocked by org rulesets. Always create a feature branch and open a pull request.
4. **Frontmatter & tag validation (`parser: v2`):**
   - Required frontmatter keys: `parser: v2`, `primary_tag`, `tags` (first element must be `tutorial>beginner`, `tutorial>intermediate`, or `tutorial>advanced`), `time` (integer minutes), `author_name`, `author_profile`.
   - Validate `primary_tag` and all `tags` against the live taxonomy:
     ```bash
     curl -fsSL https://developers.sap.com/build/tags | jq '.tags'
     ```
5. **Structure:**
   - Single `# H1` title, immediately followed by `<!-- description -->One-sentence summary.`
   - `## You will learn` and `## Prerequisites` (contiguous bullet list only), followed by `---`.
   - Every step is an `### H3` heading (optionally with `{time=5m}` or `{time=2m optional}`).
   - Keep numbered list items (`2.`, `3.`) flush with their originating `1.` (do not indent `2.` by 2+ spaces under `1.`).
6. **Canonical documentation:**
   - Authoring guide & directive references: <https://github.com/sap-tutorials/tutorials-ims/tree/main/docs/authors>
   - Canonical skills source: <https://github.com/sap-tutorials/tutorials-ims/tree/main/skills>
