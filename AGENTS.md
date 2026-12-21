# AGENTS.md — SAP Tutorials Repository (Single-Repo Workflow)

This repository holds official SAP developer tutorial source Markdown and quiz/validation
files (`rules.vr`) published to [developers.sap.com](https://developers.sap.com) by the
`sap-tutorials/tutorials-ims` platform.

This repository uses the **Single-Repo Authoring Workflow** (`#1729`) — there is no
companion `-Contribution` repository. Both QA previews (`/tutorials-qa/<slug>`) and
Production (`/tutorials/<slug>`) run from this single repository.

AI coding agents (Claude Code, OpenCode, Cursor, GitHub Copilot, Codex) working in this
repository should follow the rules below and load the specialized skills in `.claude/skills/`.

## Installed Authoring Skills (`.claude/skills/`)

| Skill | When to use |
|---|---|
| [`sap-tutorial-author`](.claude/skills/sap-tutorial-author/SKILL.md) | Writing a new tutorial, converting plain Markdown to platform directives (`:ui`, `:menu`, `:kbd`, `:icon`, `:ask`, callouts, `console`/`tree`/diff fences, `:::walkthrough`, `:::figure`, `::compare`, smart links, variables/placeholders), validating frontmatter tags, or running pre-PR lint checks. |
| [`sap-tutorial-quiz-and-grading`](.claude/skills/sap-tutorial-quiz-and-grading/SKILL.md) | Authoring or updating `tutorials/<slug>/rules.vr` — single/multiple-choice quizzes (`[VALIDATE_N]`), AI-judged free-text (`###Grading: ai-judged`), build-time AI quizzes (`[AUTOAUTHOR_*]`, `[AUTOAUTHOR_VIDEO_*]`), domain `[GRADING_CONTEXT]`, `[CODECHECK_N]`, and `[ASSERT_N]` verification specs. |
| [`sap-tutorial-branching`](.claude/skills/sap-tutorial-branching/SKILL.md) | Adding OS-conditional blocks (`Windows`/`macOS`/`Linux`/`BAS`), synced option tabs (`sync=runtime\|account\|ide`), in-tutorial branch groups (`[BRANCH_BEGIN ...]`), or step skip-runs (`skipIf`). |
| [`sap-tutorial-freshness-upgrade`](.claude/skills/sap-tutorial-freshness-upgrade/SKILL.md) | Auditing or updating tutorials for deprecated CLI flags (`cf` v8, `@sap/cds` 7–10, `npm`), CAP 10 breaking changes, `testedWith` frontmatter, and the 27 approved Tranche 1 & 2 SAP product/service name changes. |
| [`sap-blog-to-tutorial`](.claude/skills/sap-blog-to-tutorial/SKILL.md) | Converting an existing online blog post (SAP Community, Medium, Dev.to, or local HTML/Markdown) and its images into a `parser: v2` SAP developer tutorial with localized images and verified `/build/tags`. |
| [`sap-architecture-center-to-tutorial`](.claude/skills/sap-architecture-center-to-tutorial/SKILL.md) | Importing and adapting an SAP Architecture Center item (`architecture.learning.sap.com` / `SAP/architecture-center`) into a hands-on `parser: v2` tutorial with exported `.drawio` diagrams (`::diagram`), timed steps, and source attribution. |
| [`sap-tutorial-author-onboarding`](.claude/skills/sap-tutorial-author-onboarding/SKILL.md) | Interactive step-by-step onboarding coach for new SAP tutorial authors following `mission-tutorial-authoring` (GitHub access, `Tutorials Author` BTP role, Git/VS Code/worktrees, SAGE setup, first tutorial, quiz, QA preview, and PR publish). |

## Repository Conventions & Guardrails

1. **File layout:**
   - Each tutorial lives at `tutorials/<slug>/<slug>.md` with its images and optional `rules.vr` in `tutorials/<slug>/`.
   - The directory and filename basename is the canonical **slug** (`/tutorials/<slug>`). Slugs MUST be lowercase (`[a-z0-9-]`) and unique across the `sap-tutorials` org.
   - Reference images using **relative paths** (`![alt](001-step.png)`), never raw `https://github.com/...` URLs.
2. **Quizzes & `rules.vr` (`@stored-in-ims`):**
   - `tutorials/<slug>/rules.vr` lives **in this repository** right next to `<slug>.md` (set `auto_validation: true` in `<slug>.md` frontmatter whenever `rules.vr` is present).
   - All quiz and code-check validation runs server-side against HANA (`POST /content/validate-rule`, `POST /api/validate-answer`, `POST /api/codecheck`). On `main`, multiple-choice options appear unchecked (`[ ]`) and reference answers / `[CODECHECK_N] ###ReferenceSolution` bodies carry `@stored-in-ims` because secret answers live in HANA (#3421).
   - **Editing `[VALIDATE_N]` wording, options, or step order:** Stored answers are verified against a normalized question+options fingerprint (#3422). Whenever you change question text, options, `[VALIDATE_N]` step numbers, or question order, also re-mark `[x]` or write the cleartext `###Match` answer (or edit via SAGE); for `[CODECHECK_N]`, editing only `###Goal` or `###Hints` preserves the stored `###ReferenceSolution`.
   - **Adding or changing an answer (including brand-new tutorials):** On your PR branch, mark `[x]`, write `###Match`, or write `###ReferenceSolution` normally. On PR push, `.github/workflows/tutorial-pr.yml` (or SAGE's owner-gated `saveRulesVrAnswers` action, #3423) syncs the secret to HANA (staging it for brand-new slugs until first publish, #3420) and strips cleartext to `@stored-in-ims` only after the sync succeeds.
3. **PR = QA Preview, Squash & Merge = Production (No Forks — Use Branches or Git Worktrees):**
   - Direct pushes to `main` are blocked by org rulesets, and **Squash and Merge** is enforced.
   - **Do not use forks** when you have write access to `sap-tutorials/<repo>` — fork PRs receive no QA preview, no `rules.vr` answer sync, and fail the `Fork PR Guard` status check if they contain cleartext `rules.vr` answers (#3449).
   - **Git worktrees are fully supported** and recommended for parallel work and parallel AI agent sessions:
     ```bash
     git fetch origin
     git worktree add --no-track ../wt-<slug>/<repo> -b feat/<slug> origin/main
     # ... edit & commit ...
     git push -u origin feat/<slug>
     ```
     Branch from `origin/main` with `--no-track` (do not run `git checkout main` inside a linked worktree), push with `git push -u origin <branch>`, run `git pull --rebase` inside the worktree after `sap-tutorials-bot` pushes its `rules.vr` sync commit, and clean up with `git worktree remove` + `git branch -D` after Squash & Merge.
   - Opening or updating a same-repo Pull Request automatically builds `/tutorials-qa/<slug>` from the PR branch and posts a preview comment on the PR.
   - Squash-merging the PR into `main` publishes `/tutorials/<slug>` to Production.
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
   - Single-repo authoring guide: <https://github.com/sap-tutorials/tutorials-ims/blob/main/docs/authors/single-repo-workflow.md>
   - Authoring guide & directive references: <https://github.com/sap-tutorials/tutorials-ims/tree/main/docs/authors>
   - Canonical skills source: <https://github.com/sap-tutorials/tutorials-ims/tree/main/skills>
