---
name: sap-tutorial-author-onboarding
description: "Interactive, step-by-step onboarding coach for new SAP Developers tutorial authors grounded in the official Tutorial Authoring mission (https://developers.sap.com/tutorials/mission-tutorial-authoring). Hand-holds new authors through orientation, GitHub sap-tutorials organization access, Tutorials Author BTP role collection, Git/VS Code workspace and worktree setup, installing and configuring the SAGE VS Code extension, creating and validating their first v2 tutorial and rules.vr quiz, previewing on /tutorials-qa/, and publishing via single-repo Pull Request. Use when someone asks to onboard as a tutorial author, become an SAP tutorial author, set up their machine for sap-tutorials, or walk through mission-tutorial-authoring."
---

# SAP Tutorial Author Onboarding Coach

Use this skill to **hand-hold a new SAP Developers tutorial author** from zero to
their first published tutorial on [developers.sap.com](https://developers.sap.com),
following the official **Tutorial Authoring** mission
([`mission-tutorial-authoring`](https://developers.sap.com/tutorials/mission-tutorial-authoring)).

## Coaching Style

- **Be interactive and incremental — never dump all 6 phases at once.** Walk through one phase (or milestone) at a time, confirm each check passes, and then move to the next.
- **Verify locally when possible.** If you have terminal access in the author's environment, offer to run quick read-only checks (`git --version`, `git config user.email`, `gh auth status`, folder path check for OneDrive, `/build/tags` reachability) so friction is caught immediately.
- **Fetch the live mission tutorial when going deep.** Every tutorial in `mission-tutorial-authoring` is readable live as clean Markdown without auth:
  ```bash
  curl -fsSL "https://developers.sap.com/tutorials/<slug>.md"
  ```
  (Or via the `sap-developers-search` MCP tool `get_tutorial_step(slug, stepNumber, format='markdown')`.) Fetch the exact tutorial whenever the author wants full step-by-step details, examples, or troubleshooting for a specific topic.
- **Support contacts** (mention whenever the author needs access grants or human review):
  - **Developer Tutorial Authors** channel in Microsoft Teams (for SAP-internal authors)
  - The tutorials maintainer contact listed in [`authoring-workspace-setup`](https://developers.sap.com/tutorials/authoring-workspace-setup) or a GitHub issue on `sap-tutorials/tutorials-ims`

---

## Step 0 — Quick Author Intake (Always Start Here)

Before jumping into setup commands, ask the author 4 short questions so you can
skip steps they already finished and tailor commands to their OS:

1. **Contributor type:** Are you an SAP employee / internal contributor (needs `sap-tutorials` org invite + `Tutorials Author` BTP role) or an external community contributor (Markdown-only fork PRs)?
2. **Target topic repository:** Which product/topic repository under `sap-tutorials` will you contribute to (e.g. `developer-advocates`, `btp-dev-guidance`, `abap-core-development`, etc.)?
3. **Workstation OS:** Windows, macOS, or Linux?
4. **Starting point:** Which of these do you already have ready?
   - [ ] Public GitHub.com account with 2FA enabled + verified work email
   - [ ] `sap-tutorials` GitHub org membership & topic repo write access
   - [ ] **`Tutorials Author`** BTP role collection (`Tutorial.Author` scope)
   - [ ] Current Git & Visual Studio Code installed
   - [ ] SAGE VS Code extension installed from `developers.sap.com/api-docs/sage/`

Skip straight to the first unchecked item below!

---

## Phase 1 — Orientation (`group-tutorial-authoring-orientation`)

**Reference tutorial:** [`authoring-big-picture`](https://developers.sap.com/tutorials/authoring-big-picture) (20 min)

Make sure the new author understands four foundational concepts before touching Git:

1. **What makes a tutorial:** Hands-on, **10–30 minute**, outcome-driven unit that teaches *why* + *how* to reach a verifiable result. Tutorials complement — rather than duplicate — SAP Help Portal (`help.sap.com`) and `SAP-samples`.
2. **Catalog hierarchy:**
   - **Tutorial** (`/tutorials/<slug>`) — single 10–30 min unit
   - **Group** (`/tutorials/group-<slug>`) — 2–6 ordered tutorials forming a milestone
   - **Mission** (`/tutorials/mission-<slug>`) — complete learning path rolling up badges & App Space event scores
3. **Single-Repo Authoring Model:** `<slug>.md`, co-located images, and `rules.vr` live side-by-side under `sap-tutorials/<repo>/tutorials/<slug>/`. One Pull Request against `main` builds your QA preview at `/tutorials-qa/<slug>`, stages quiz secrets to SAP HANA Cloud (`@stored-in-ims`), and **Squash and merge** publishes `/tutorials/<slug>` to Production in 1–2 minutes.
4. **Dual human + AI audience & author commitments:** Every published tutorial also serves `.md`, downloadable `/skill` bundles, `/llms.txt`, and MCP endpoints. Authors own **120 / 180-day freshness reviews** (`testedWith`), blind learner feedback replies, and approved SAP product/service naming.

**Checkpoint 1:** Confirm the author has a clear 10–30 min outcome in mind for their first tutorial (or knows which existing tutorial they plan to update).

---

## Phase 2 — Access, Git & Workspace Setup (`group-tutorial-authoring-set-up-your-machine`, Part 1)

**Reference tutorial:** [`authoring-workspace-setup`](https://developers.sap.com/tutorials/authoring-workspace-setup) (20 min)

Walk the author through each sub-step and verify completion:

1. **GitHub.com account & `sap-tutorials` org membership:**
   - Verify 2FA is active and SAP work email is verified under GitHub **Settings → Emails**.
   - **SAP employees:** Follow [`authoring-workspace-setup`](https://developers.sap.com/tutorials/authoring-workspace-setup) to link your public GitHub.com username via the SAP Open Source Portal, request membership in **`sap-tutorials`**, and accept the invite at `https://github.com/orgs/sap-tutorials/invitation`.
   - Post in the **Developer Tutorial Authors** MS Teams channel (or use the maintainer contact listed in `authoring-workspace-setup`) naming your target topic repo so maintainers add you to its author team.
   - *(External community contributors without write access: skip org membership and fork the public repo for Markdown-only PRs.)*

2. **Request the `Tutorials Author` BTP role collection:**
   - Request **`Tutorials Author`** (`Tutorial.Author` scope — regular authors do **not** need `Tutorials Admin`) in **Developer Tutorial Authors** on Teams or via the maintainer contact in `authoring-workspace-setup` with your SAP email / IAS user ID.
   - **Critical gotcha:** Once granted, **sign out of `https://developers.sap.com` completely and sign back in** so XSUAA issues a fresh token with `Tutorial.Author`. Otherwise `/tutorials-qa/*` and SAGE return `403 Forbidden`.

3. **Install & configure Git and VS Code:**
   ```bash
   git config --global user.name "<Your Full Name>"
   git config --global user.email "<your-verified-github-email>"
   git config --global core.autocrlf input
   git --version
   ```
   - **OSPO attribution warning:** `user.email` MUST match a verified email on your GitHub.com account; unattributed commits trigger OSPO's extra-approval rule requiring **2** reviewers instead of 1.
   - **Auth:** Prefer HTTPS via VS Code **Sign in with GitHub** / Git Credential Manager, or an **Ed25519 SSH key protected by a strong non-empty passphrase** (never passphrase-less SSH keys).

4. **Clone directly outside cloud-synced folders (No Forks!):**
   - Pick a local folder **outside** OneDrive, iCloud Drive, or Dropbox (cloud sync daemons lock `.git/index.lock` and corrupt repos) — e.g. `C:\sap-tutorials`, `D:\projects\sap-tutorials`, or `~/projects/sap-tutorials`.
   - **SAP-internal authors with write access must clone `sap-tutorials/<repo>` directly — do NOT fork.** Fork PRs lose QA previews and `rules.vr` answer sync, and fail `Fork PR Guard` on cleartext quiz answers (#3449).
   - For parallel tutorials or parallel AI agent sessions, recommend **Git worktrees**:
     ```bash
     git fetch origin
     git worktree add --no-track ../wt-<slug>/<repo> -b feat/<slug> origin/main
     ```

**Checkpoint 2:** `git fetch` succeeds cleanly in VS Code / terminal with zero auth prompts, and the repo is cloned outside OneDrive.

---

## Phase 3 — Install & Configure SAGE (`group-tutorial-authoring-set-up-your-machine`, Part 2)

**Reference tutorials:**
- [`sage-getting-started`](https://developers.sap.com/tutorials/sage-getting-started) (25 min)
- [`sage-agentic-authoring-and-studios`](https://developers.sap.com/tutorials/sage-agentic-authoring-and-studios) (30 min)

Walk the author through SAGE installation:

1. Sign in to **[https://developers.sap.com/api-docs/sage/](https://developers.sap.com/api-docs/sage/)** (requires `Tutorials Author`) and download the latest `.vsix`.
2. In VS Code, open Command Palette (`Ctrl+Shift+P` / `Cmd+Shift+P`) → **Extensions: Install from VSIX...** → install the `.vsix` → click the **SAGE** owl icon in the Activity Bar.
3. Click **Setup Workspace** (`Sage: Setup Workspace`):
   - Pick the non-OneDrive local directory.
   - Select your `sap-tutorials/<group>` repo group(s).
   - **Sign in to GitHub** and **Sign in to SAP Developers** (`/sap-oauth/authorize`).
   - Click **Complete Setup** — SAGE clones/links your repos and automatically wires the **SAP Developers MCP servers** (`.vscode/mcp.json` & `.mcp.json`) and **`.claude/skills/`** authoring skills!
4. Run **Sage: Initialize Session** and verify the three sidebar views (**My Tutorials**, **My GitHub Issues**, **My Pull Requests**) and the line-1 tutorial CodeLens actions (preview, QA preview, validate, `rules.vr` studio, and step recording).
5. Point out key studios for later: **Front Matter Studio** (`Sage: Edit Current File Front Matter` with live `/build/tags` search and `testedWith` auto-detect), **Graphical Validation Rules Studio** (auto-hydrates and saves `@stored-in-ims` answers with HANA), **side-by-side idle-debounced Preview** (`Mod+Shift+V`), and **PAT management** at `https://developers.sap.com/me`.

**Checkpoint 3:** Author can open any tutorial `.md` in VS Code and render side-by-side Horizon Preview cleanly.

---

## Phase 4 — Write & Modernize Your First Tutorial

**Reference tutorials in `mission-tutorial-authoring`:**

| Group | Tutorial slugs | Focus |
|---|---|---|
| **Write & Update** (`group-tutorial-authoring-write-update`) | `authoring-create-tutorial`, `authoring-starter-template`, `tutorial-platform-feature-cookbook`, `use-variables-in-tutorials`, `authoring-update-tutorial` | Slugs, `parser: v2` frontmatter, `/build/tags`, variables/placeholders, starter template, refreshing & renaming |
| **Modern Authoring Features** (`group-modern-authoring-features`) | `directive-ui-instructions`, `directive-code-blocks`, `directive-callouts`, `directive-synced-option-tabs`, `directive-rich-media`, `directive-content-reuse` | `:ui`/`:menu`/`:kbd`/`:icon`/`:ask`, `console`/`tree`/diff/`:::walkthrough`, callouts, synced tabs, `:::figure`/`::diagram`/`::compare`/hotspots, `::requires`/`::include` |

Guide the author through creating their first tutorial folder on a new branch (`feat/<slug>`):
1. Check slug availability (`SAGE: Create New Tutorial`, MCP `check_slug_available`, or `GET https://developers.sap.com/content/hashes`).
2. Scaffold `tutorials/<slug>/<slug>.md` with verified `/build/tags` (`primary_tag`, level tag first in `tags`), integer `time`, `author_name`, `author_profile`, `testedWith`, and `placeholders: auto`.
3. Write `# Title`, `<!-- description -->`, `## You will learn`, contiguous bullet `## Prerequisites`, `---`, and timed `### Step {time=Xm}` headings with relative co-located images.
4. **Hand off to specialized skills as needed:**
   - Writing/modernizing from scratch → [`sap-tutorial-author`](../sap-tutorial-author/SKILL.md)
   - Multi-OS / multi-runtime tracks → [`sap-tutorial-branching`](../sap-tutorial-branching/SKILL.md)
   - Converting an existing blog post → [`sap-blog-to-tutorial`](../sap-blog-to-tutorial/SKILL.md)
   - Importing from SAP Architecture Center → [`sap-architecture-center-to-tutorial`](../sap-architecture-center-to-tutorial/SKILL.md)
   - Updating an existing tutorial → [`sap-tutorial-freshness-upgrade`](../sap-tutorial-freshness-upgrade/SKILL.md)

**Checkpoint 4:** Draft `<slug>.md` renders in SAGE side-by-side Preview with 0 validation errors in VS Code Problems (`Mod+Shift+M`).

---

## Phase 5 — Add Validation & AI Features (`group-tutorial-authoring-validation-ai`)

**Reference tutorials:**
- [`authoring-validation-rules`](https://developers.sap.com/tutorials/authoring-validation-rules) — `rules.vr` fundamentals (`[VALIDATE_N]`)
- [`use-validate-to-ai-grade-free-text-answers`](https://developers.sap.com/tutorials/use-validate-to-ai-grade-free-text-answers) — `###Grading: ai-judged` + `[GRADING_CONTEXT]`
- [`use-codecheck-to-ai-grade-reader-code`](https://developers.sap.com/tutorials/use-codecheck-to-ai-grade-reader-code) — `[CODECHECK_N]` (with opt-in file upload)
- [`use-autoauthor-to-generate-quiz-questions`](https://developers.sap.com/tutorials/use-autoauthor-to-generate-quiz-questions) — `[AUTOAUTHOR_*]` & `[AUTOAUTHOR_VIDEO_*]`
- [`use-assertions-and-challenges`](https://developers.sap.com/tutorials/use-assertions-and-challenges) — `[ASSERT_N]` (powers downloadable `verify.sh`) & `[CHALLENGE_*]`

Coach the author on adding a starter `tutorials/<slug>/rules.vr` (on single-repo and `-Contribution` repositories, load the `sap-tutorial-quiz-and-grading` skill from `.claude/skills/` for exact syntax):
1. Set `auto_validation: true` in `<slug>.md` frontmatter.
2. Add at least one `[VALIDATE_N]` where `N` matches the exact 1-based `###` step number.
3. **Explain the `@stored-in-ims` workflow clearly:**
   - Write real `[x]` / cleartext `###Match` on your PR branch (or edit in SAGE's Graphical Validation Rules Studio).
   - Never type `@stored-in-ims` by hand for a brand-new question.
   - On PR push, `.github/workflows/tutorial-pr.yml` (or SAGE's `saveRulesVrAnswers`) stages the secret answer in SAP HANA Cloud and strips cleartext to `@stored-in-ims` automatically before merge.

**Checkpoint 5:** `tutorials/<slug>/rules.vr` matches `<slug>.md` step numbers and `auto_validation: true` is set.

---

## Phase 6 — QA Preview, Peer Review, Publish & Lifecycle (`group-tutorial-authoring-publish-organize-maintain`)

**Reference tutorials:**
- [`directive-authoring-aids`](https://developers.sap.com/tutorials/directive-authoring-aids) — QA-only `%%` notes & `:::qa-only` blocks
- [`authoring-publish-tutorial`](https://developers.sap.com/tutorials/authoring-publish-tutorial) — PR lifecycle, QA preview, OSPO review, Squash & Merge
- [`authoring-groups-and-missions`](https://developers.sap.com/tutorials/authoring-groups-and-missions) — organizing Groups, Missions & visibility tiers
- [`authoring-lifecycle-and-feedback`](https://developers.sap.com/tutorials/authoring-lifecycle-and-feedback) — 120/180-day freshness, blind learner feedback
- [`authoring-retire-tutorial`](https://developers.sap.com/tutorials/authoring-retire-tutorial) — abandoning drafts, moving, or retiring tutorials safely
- *(Supporting reference outside mission completion: [`fcms-upload-file`](https://developers.sap.com/tutorials/fcms-upload-file) for developer downloads.)*

Guide the author through their **first Pull Request**:
1. Push the same-repo feature branch (`git push -u origin feat/<slug>`) and open a PR against `main` (`gh pr create --base main ...`). Keep PRs to **1–20 tutorial folders**.
2. Wait ~30–90 seconds for **Tutorial PR (QA Preview & Quiz Answer Sync)** (`tutorial-pr.yml`):
   - If `sap-tutorials-bot` pushes a `chore(rules): sync quiz answers to HANA and strip cleartext` commit, run `git pull --rebase` locally before making more edits.
   - **Wait for the bot commit to finish BEFORE requesting peer review** so the bot push does not dismiss an early approval under OSPO branch protection!
3. Open the `/tutorials-qa/<slug>` link posted in the sticky PR comment, confirm the yellow **QA Preview** banner, test every screenshot/diagram (light & dark Horizon themes), code copy button, and quiz answer, and remove any temporary `%%` / `:::qa-only` notes.
4. Request 1 peer reviewer (repo owner or **Developer Tutorial Authors** Teams channel), resolve review threads, and click **Squash and merge** (`gh pr merge --squash`).
5. Wait **1–2 minutes** and verify the live page at `https://developers.sap.com/tutorials/<slug>`!

---

## First-Day Troubleshooting Quick Reference

| Blocker | Cause & Fix |
|---|---|
| `403 Forbidden` on `/tutorials-qa/<slug>` or `/api-docs/sage/` | Missing `Tutorials Author` role or stale browser session. Sign out of `developers.sap.com` and sign back in (or test in incognito with the corporate account). Request the role in **Developer Tutorial Authors** Teams channel (or via the maintainer contact in `authoring-workspace-setup`). |
| `.git/index.lock` errors or slow Git | Repo was cloned inside OneDrive / iCloud / Dropbox. Move clone to a non-synced folder (`C:\sap-tutorials`, `D:\projects`, `~/projects`). |
| PR requires **2** approvals instead of 1 | Commit `user.email` does not match a verified GitHub.com email. Fix `git config --global user.email` and amend/recommit. |
| `Fork PR Guard` fails / no QA preview comment | PR was opened from a personal fork. SAP-internal authors with write access should push a branch (or Git worktree) directly to `sap-tutorials/<repo>`. |
| `git push` rejected (`non-fast-forward`) | `sap-tutorials-bot` pushed its `rules.vr` `@stored-in-ims` sync commit. Run `git pull --rebase` and push again. |
| `HTTP 409 answer_fingerprint_mismatch` | Question wording, options, or step order changed while `@stored-in-ims` remained. Re-mark `[x]` or re-enter cleartext `###Match` (or save via SAGE) and push. |
| Tag rejected / missing from `/build/tags` | Tags are governed centrally in SAP Semaphore. Pick the closest existing parent tag from `GET https://developers.sap.com/build/tags` and request new terms in **Developer Tutorial Authors** on Teams. |
