---
name: sap-architecture-center-to-tutorial
description: "Import and adapt an SAP Architecture Center item (reference architecture, golden path, north-star architecture, or agent architecture from architecture.learning.sap.com or SAP/architecture-center) into a hands-on SAP developer tutorial (v2 parser) for developers.sap.com. Resolves live URLs to SAP/architecture-center source files on the dev branch, converts multi-page Docusaurus MDX and admonitions, acquires or exports .drawio diagrams as accessible ::diagram SVGs/PNGs, translates architectural flows into timed hands-on steps, validates /build/tags, applies approved SAP product naming, and prepares a single-repo PR with source attribution. Use when asked to import a tutorial from SAP Architecture Center, convert a ref-arch / RAxxxx item, or turn an architecture.learning.sap.com URL into a tutorial."
---

# Import an SAP Developer Tutorial from SAP Architecture Center

Use this skill when an author wants to turn an item from the
[SAP Architecture Center](https://architecture.learning.sap.com) (backed by the
public [`SAP/architecture-center`](https://github.com/SAP/architecture-center)
repository) into an outcome-driven, hands-on `parser: v2` SAP developer tutorial
for [developers.sap.com](https://developers.sap.com).

> **Companion skills:** Load [`sap-tutorial-author`](../sap-tutorial-author/SKILL.md)
> for full v2 directive syntax and [`sap-tutorial-freshness-upgrade`](../sap-tutorial-freshness-upgrade/SKILL.md)
> for Tranche 1 & 2 SAP product naming and CLI rules. When scaffolding `rules.vr`
> in a single-repo or `-Contribution` workspace, also load
> `sap-tutorial-quiz-and-grading` (installed under `.claude/skills/` in those repos).

---

## Key Facts About `SAP/architecture-center`

- **Default branch is `dev` (not `main`).** Always query `ref=dev` (or resolve dynamically via `gh api repos/SAP/architecture-center --jq '.default_branch'`).
- **URL slugs differ from folder names.** Live URLs use short hex IDs such as `https://architecture.learning.sap.com/docs/ref-arch/1a8cb9`, while the GitHub source lives in numbered directories like `docs/ref-arch/RA0010/readme.md` (with `id: 1a8cb9` and `slug: /ref-arch/1a8cb9` in YAML frontmatter).
- **Content families in `SAP/architecture-center`:**
  - `docs/ref-arch/RAxxxx/` — Solution Reference Architectures (often multi-page with numbered sub-folders like `1-.../readme.md`, `2-.../readme.md`)
  - `docs/golden-path/` — Golden Path architectures
  - `docs/north-star-arch/` — North-Star architectures
  - `docs/agent/` — AI Agent architectures
  - `docs/community/` — Community architectures
- **Diagrams are `.drawio` files (`![drawio](drawio/<name>.drawio)`).** Docusaurus compiles `.drawio` files into SVG/PNG images at build time via `drawio-resources`. **The SAP tutorials platform does NOT render `.drawio` files** — every diagram must be fetched as a rendered SVG/PNG or exported to `.svg`/`.png` and embedded via `::diagram[...]{alt="..."}` or `:::figure[...]`.
- **Taxonomy differs.** Architecture Center tags (`appdev`, `eda`, `buildworkzone`, `aws`, `azure`, `gcp`) are **not** valid developers.sap.com `/build/tags` entries — always map them to verified `/build/tags` values.

---

## Global Guardrails

- **Never push directly to `main`/`master`.** Always create a feature branch (or linked Git worktree) inside `sap-tutorials/<repo>` and open a Pull Request. **Do not fork if you have write access** (#3449); external community contributors without write access may open a Markdown-only fork PR.
- **Never commit raw `.drawio` image links** (`![drawio](...drawio)`) into `<slug>.md`.
- **Never invent fake CLI commands or unverified code.** Where a reference architecture describes a conceptual pattern without concrete implementation steps, either wire a verified linked `SAP-samples` / official CLI workflow or mark steps that need live verification with QA-only author notes (`%% @author: verify exact command/output %%`) and flag them clearly in the Phase A report.
- **Stop for human review before committing or opening a PR.**

---

## Phase A — Resolve, Convert & Validate Locally

### Step 1 — Resolve the Architecture Center Item & Source Commit SHA

Accept any of:
- Live URL: `https://architecture.learning.sap.com/docs/ref-arch/<id>` (or `/docs/golden-path/...`, `/docs/north-star-arch/...`, `/docs/agent/...`)
- Folder ID: e.g. `RA0010`
- GitHub path: e.g. `docs/ref-arch/RA0010`

Resolve the default branch, exact folder path, and source commit SHA:

```bash
export GH_HOST=github.com
AC_REPO="SAP/architecture-center"
AC_BRANCH=$(gh api "repos/${AC_REPO}" --jq '.default_branch')   # typically: dev

# If given a live URL slug (e.g. /ref-arch/1a8cb9), locate its folder via GitHub code search:
gh api -X GET search/code \
  -f q="repo:${AC_REPO} path:docs \"slug: /ref-arch/<id>\"" \
  --jq '.items[].path'

# List all files and sub-folders in the resolved item directory:
gh api "repos/${AC_REPO}/contents/<item-folder>?ref=${AC_BRANCH}" --jq '.[] | "\(.type)\t\(.path)"'

# Record source commit SHA for PR attribution:
SOURCE_SHA=$(gh api "repos/${AC_REPO}/commits?sha=${AC_BRANCH}&path=<item-folder>&per_page=1" --jq '.[0].sha')
```

### Step 2 — Inspect Structure & Decide Tutorial Scope

Many reference architectures have a root `readme.md` plus multiple numbered sub-pages (`1-.../readme.md`, `2-.../readme.md`, etc.).

1. Read the root `readme.md` and list all sub-pages and linked `SAP-samples` / code repositories.
2. Check tutorial scope against the **10–30 minute outcome-driven** standard:
   - **Single-page RA (or focused sub-page):** Convert into **one hands-on tutorial**.
   - **Multi-page RA (3+ sub-pages):** Present the sub-page map to the author and propose either:
     - **Option A:** One tutorial focused on the primary architecture + one concrete implementation flow, or
     - **Option B:** A **Tutorial Group** outline (1 architecture walkthrough tutorial + N hands-on implementation tutorials), drafting the first chosen tutorial now.
3. Confirm target `sap-tutorials/<repo>`, lowercase `[a-z0-9-]` `<slug>` (verify availability via `curl -fsSL https://developers.sap.com/content/hashes | jq --arg s "<slug>" 'has($s)'` or SAGE/MCP `check_slug_available`), `author_name`, and `author_profile`.

### Step 3 — Fetch Markdown & Acquire Diagrams as SVG/PNG

1. Download the selected `readme.md` file(s) from `SAP/architecture-center` at `${AC_BRANCH}`.
2. For every image and `.drawio` diagram referenced in the source (`![drawio](drawio/<name>.drawio)`, `![...](images/...)`, or ` ```mermaid ` blocks):
   - **Standard PNG/JPG/SVG images:** Download directly from `https://raw.githubusercontent.com/SAP/architecture-center/${AC_BRANCH}/<item-folder>/<relative-path>` into `tutorials/<slug>/` with numbered, lowercase names (`01-<name>.svg`, `02-<name>.png`).
   - **`.drawio` diagrams (choose first working option):**
     1. **Fetch rendered SVG/PNG from the live Architecture Center page:** Fetch `https://architecture.learning.sap.com/docs/...` and locate the compiled solution diagram `<img src="...">` / SVG URL generated by Docusaurus, download it into `tutorials/<slug>/01-<diagram>.svg` (or `.png`), and verify it is valid SVG/PNG (not HTML).
     2. **Export locally via Draw.io CLI:** Download the `.drawio` file to a temp directory and export:
        ```bash
        drawio -x -f svg -o "tutorials/<slug>/01-<diagram>.svg" "/tmp/<diagram>.drawio"
        # Or PNG fallback:
        # drawio -x -f png --scale 2 -o "tutorials/<slug>/01-<diagram>.png" "/tmp/<diagram>.drawio"
        ```
     3. **If neither is available in the current environment:** Add an explicit **BLOCKER flag** in the Phase A report instructing the author to export the `.drawio` diagram to SVG/PNG (e.g. via the Draw.io desktop app or VS Code Draw.io extension) and save it as `tutorials/<slug>/01-<diagram>.svg` before opening the PR.
   - **Embed diagrams using `::diagram` (or hotspot screenshots):**
     ```markdown
     ::diagram[01-solution-architecture.svg]{alt="End-to-end architecture diagram showing end users authenticating via SAP Cloud Identity Services to SAP Build Work Zone and integrating backend apps through SAP BTP HTML5 Application Repository and SAP Cloud Connector" caption="Solution architecture (adapted from SAP Architecture Center)"}
     ```
     > **`alt` is mandatory on `::diagram` — the build fails without it.** Include `src-dark="01-solution-architecture-dark.svg"` if you provide a dark-mode variant.

### Step 4 — Convert Docusaurus MDX & Bridge Architecture → Hands-On Steps

1. **Strip Docusaurus frontmatter** (`id`, `slug`, `sidebar_position`, `sidebar_label`, `image`, `hide_table_of_contents`, `hide_title`, `toc_*`, `draft`, `unlisted`, `contributors`, `discussion`, `last_update`). Retain `title`, `description`, and key topics as inputs for `parser: v2` frontmatter.
2. **Convert Docusaurus syntax to `parser: v2`:**

   | Docusaurus / Architecture Center syntax | SAP Tutorial `parser: v2` syntax |
   |---|---|
   | `:::info [Title]` / `:::note [Title]` | `> [!NOTE]` (or `> [!DETAILS] Title` for long reference blocks) |
   | `:::tip [Title]` | `> [!TIP]` |
   | `:::caution [Title]` / `:::warning [Title]` | `> [!WARNING]` |
   | `:::danger [Title]` | `> [!CAUTION]` |
   | `<Tabs><TabItem value="x" label="AWS">…</TabItem></Tabs>` | `[OPTION BEGIN [AWS]]` … `[OPTION END]` (add `sync=` if repeated across steps) |
   | `import ... from '@site/...'` / custom JSX widgets | Remove imports; convert JSX callouts/cards into standard Markdown, tables (`{.sortable .filterable}`), `:help[...]`, or `::requires[...]` |
   | `![drawio](drawio/foo.drawio)` | `::diagram[01-foo.svg]{alt="..." caption="..."}` |
   | `a.`, `b.` nested sub-lists under numbered flows | Standard indented bullet lists (`-`) or flush numbered steps (`1.`, `2.`, `3.`) |

3. **Translate conceptual architecture into hands-on tutorial structure:**
   - **Title (`# H1`):** Imperative, verb-led (e.g. `# Implement Event-Driven Integration on SAP BTP with Advanced Event Mesh`).
   - **`<!-- description -->`:** 1–2 crisp sentences on the next line.
   - **`## You will learn`:** 3–5 concrete architectural + hands-on outcomes.
   - **`## Prerequisites`:** Contiguous bullet list only — enumerate required SAP BTP subaccount/entitlements, services, CLIs, and any linked `SAP-samples` starter repo.
   - **`---`** separator, then timed **`###` (`H3`) steps**:
     - **Step 1 (`{time=4m}`):** `### Explore the solution architecture and flow {time=4m}` — embed `::diagram[...]` (or `![...](...){hotspots="..."}` mapping numbered architectural flow steps) and summarize the key components in a `{.sortable .filterable}` table.
     - **Step 2..N (`{time=Xm}`):** Concrete implementation steps — provisioning/configuring the BTP services, cloning/deploying any linked reference sample (or configuring destinations/events/work-zone channels), testing the end-to-end flow (`> [!RESULT]`), and handling common errors (`> [!TROUBLESHOOT] Title`).
     - **Optional deep-dive step (`{time=3m optional}`):** Security, sizing, hyperscaler variants (`[OPTION BEGIN [AWS]]` / `[OPTION BEGIN [Azure]]` / `[OPTION BEGIN [GCP]]`), or operational considerations from the RA's `Characteristics` / `Security` sections.
   - **Source attribution:** Include a clean link to the canonical SAP Architecture Center page (`https://architecture.learning.sap.com/docs/...`) in the intro or closing resources so learners can always access the full reference architecture and downloadable `.drawio` source.

### Step 5 — Validate Taxonomy Tags & SAP Naming

1. **Map Architecture Center tags to live `/build/tags`** — never copy `SAP/architecture-center` tags verbatim:
   ```bash
   curl -fsSL https://developers.sap.com/build/tags | jq '.tags[] | select(contains("<product>"))'
   ```
   - `parser: v2`
   - `primary_tag`: verified against `/build/tags`
   - `tags`: starts with `tutorial>beginner`, `tutorial>intermediate`, or `tutorial>advanced`; all entries verified in `/build/tags`
   - `time`: integer minutes
   - `author_name`, `author_profile`, optional `testedWith`, `placeholders: auto`, `syncTabs: auto`
2. **Audit SAP product & service naming** against Tranche 1 & 2 rules (`sap-tutorial-freshness-upgrade`) and the live **SAP Naming Center** (`lookup_sap_term` on `/mcp/search` or `GET https://developers.sap.com/build/glossary`). Architecture Center pages occasionally contain legacy product names (such as `SAP BTP, Cloud Foundry runtime` → **Cloud Foundry runtime on SAP platform**).
3. **Modernize UI prose & code blocks** (`:ui`, `:menu`, `:kbd`, `:icon`, ```` ```console ````, `:::walkthrough`, `<YOUR_...>` placeholders).

### Step 6 — Offer a Validation Quiz (`rules.vr`)

Ask the author whether to include `rules.vr`:
- Architecture comprehension `[VALIDATE_N]` questions (single-choice, multiple-choice, or `###Grading: ai-judged` free-text on why a component or pattern is chosen)
- `[ASSERT_N]` CLI/HTTP/file assertions for hands-on verification steps
- `[AUTOAUTHOR_ALL]` for build-time auto-generated questions

Place `rules.vr` in `tutorials/<slug>/rules.vr` for Single-Repo topics (cleartext `[x]` / `###Match` on the PR branch → auto-synced to `@stored-in-ims` by `tutorial-pr.yml`) or `<repo>-Contribution/tutorials/<slug>/rules.vr` for legacy dual-repo topics. Set `auto_validation: true` only when `rules.vr` exists.

### Step 7 — Pre-PR Lint & Phase A Review Report (STOP for Confirmation)

Verify:
- [ ] Zero raw `.drawio` references remain; every diagram/image exists locally in `tutorials/<slug>/` with a relative path
- [ ] Every `::diagram[...]` has a non-empty `alt="..."` attribute
- [ ] Zero Docusaurus `:::info` / `<Tabs>` / `import ... from '@site/...'` artifacts remain
- [ ] Single `# H1`, `<!-- description -->`, `## You will learn`, contiguous bullet `## Prerequisites`, `---`, timed `###` steps
- [ ] `primary_tag` and all `tags` verified against `/build/tags`
- [ ] Approved SAP product & service names applied; no deprecated CLI flags
- [ ] Source attribution link to `https://architecture.learning.sap.com/docs/...` included
- [ ] If inside a `tutorials-ims` checkout, run `npx tsx scripts/lint-tutorial-markdown.ts <slug>` (or **Sage: Validate Tutorial** in VS Code)

Print the **Phase A Draft Report**:
1. Architecture Center source URL, resolved `SAP/architecture-center` path(s), and `${SOURCE_SHA}`
2. Files created (`tutorials/<slug>/<slug>.md`, exported SVG/PNG diagrams, optional `rules.vr`)
3. Diagram status (exported/fetched vs. any BLOCKER requiring manual `.drawio` export)
4. Hands-on gaps / `%% @author` QA notes requiring live verification
5. Verified tags & estimated time

**STOP and wait for explicit author confirmation** before committing or opening a Pull Request.

---

## Phase B — Branch, Commit & Open Pull Request (After Confirmation)

Detect repo mode by checking whether `.github/workflows/tutorial-pr.yml` exists in `sap-tutorials/<repo>`.

### Single-Repo Topics (`tutorial-pr.yml` present — preferred)

1. Create a fresh same-repo branch (or linked Git worktree — do not fork if you have write access):
   ```bash
   git fetch origin
   git switch -c feat/<slug> origin/main
   # Or via Git worktree:
   # git worktree add --no-track ../wt-<slug>/<repo> -b feat/<slug> origin/main
   ```
2. Commit, push, and open the PR with full source attribution:
   ```bash
   git add tutorials/<slug>/
   git commit -m "feat(<slug>): import tutorial from SAP Architecture Center (<RA-id>)

Source: https://github.com/SAP/architecture-center/tree/${SOURCE_SHA}/<item-folder>"
   git push -u origin feat/<slug>
   gh pr create --base main \
     --title "Add <slug> tutorial (adapted from SAP Architecture Center <RA-id>)" \
     --body "Adapts SAP Architecture Center item (<live-url>, \`SAP/architecture-center@${SOURCE_SHA}\`) into a hands-on \`parser: v2\` tutorial with exported SVG/PNG diagrams and verified \`/build/tags\` metadata."
   ```
3. **Post-PR reminder:**
   - Wait ~30–90 seconds for `tutorial-pr.yml` to sync `rules.vr` secrets (`@stored-in-ims`) and post `/tutorials-qa/<slug>`.
   - Run `git pull --rebase` if `sap-tutorials-bot` pushed a sync commit.
   - Resolve any `%% @author` QA notes before requesting final peer review, verify `/tutorials-qa/<slug>` (including dark-mode diagram legibility), and publish via **Squash and merge**.

### Legacy Dual-Repo Topics (no `tutorial-pr.yml`; companion `<repo>-Contribution` exists)

1. Branch from `origin/main` in `sap-tutorials/<repo>-Contribution`, commit `tutorials/<slug>/<slug>.md`, exported diagrams, and optional `tutorials/<slug>/rules.vr` with the `Source:` commit SHA attribution, and open a PR against `main` to preview at `/tutorials-qa/<slug>`.
2. After QA verification, promote `<slug>.md` and exported diagrams (never `rules.vr`) to PROD using the `tutorial-qa-to-prod` skill in the `-Contribution` repository.
