---
name: sap-tutorial-author
description: Write, modernize, and lint SAP developer tutorials for developers.sap.com (v2 parser). Use when creating a new tutorial, upgrading plain Markdown to use platform directives (:ui, :menu, :kbd, :icon, :ask, callouts, console/diff/tree code blocks, :::walkthrough, :::figure, ::compare, smart links, variables/placeholders), validating frontmatter tags against /build/tags, or running pre-PR quality checks in any sap-tutorials repository.
---

# SAP Tutorial Author — Write, Modernize & Lint Tutorials

Use this skill when writing a new tutorial, reviewing or modernizing an existing
tutorial's Markdown, or preparing a tutorial pull request for any repository in
the [`sap-tutorials`](https://github.com/sap-tutorials) GitHub organization.

## 1. Repository & File Layout Conventions

- **Single-Repo Authoring (`#1729` — migrated repositories carrying `.github/workflows/tutorial-pr.yml`, starting with `developer-advocates`):**
  - Both `<slug>.md` and `rules.vr` live side-by-side at `sap-tutorials/<repo>/tutorials/<slug>/`.
  - Opening or updating a Pull Request automatically builds `/tutorials-qa/<slug>` from the PR branch; Squash-merging to `main` publishes to Production (`/tutorials/<slug>`).
  - Quiz answers in `rules.vr` are stored server-side in HANA (`@stored-in-ims`); PR branches automatically sync & strip any newly authored `[x]` or `###Match` answers before merge.
- **Legacy Dual-Repo Authoring (unmigrated `-Contribution` repositories):**
  - Public PROD source: `sap-tutorials/<repo>/tutorials/<slug>/<slug>.md`.
  - Private QA source & quizzes (`rules.vr`): `sap-tutorials/<repo>-Contribution/tutorials/<slug>/<slug>.md` and `rules.vr`.
- **Slug rules:** The filename (without `.md`) is the canonical **slug**. Slugs MUST be **lowercase** (`[a-z0-9-]`) and globally unique across `sap-tutorials`.
- **Images:** Place images in the `<slug>/` folder next to `<slug>.md` and reference them with **relative paths** (`![alt](001-setup.png)`), never raw `https://github.com/...` URLs.
- **Branch protection, Git worktrees & no forks:** Direct pushes to `main`/`master` are blocked by org rulesets. Always create a feature branch **in `sap-tutorials/<repo>`** (or use **Git worktrees** via `git fetch origin && git worktree add --no-track ../wt-<slug>/<repo> -b feat/<slug> origin/main` + `git push -u origin feat/<slug>` for parallel work and parallel AI agent sessions) and open a pull request. Do **not** fork if you have write access — fork PRs lose QA previews and `rules.vr` answer sync, and `Fork PR Guard` fails the PR check on cleartext `rules.vr` edits (#3449).

---

## 2. Tutorial Anatomy (`parser: v2`)

Every tutorial consists of **YAML frontmatter**, a **Title + Introduction**, and **`###` Steps**.

```markdown
---
parser: v2
auto_validation: true
primary_tag: software-product>sap-cloud-application-programming-model
tags:
  - tutorial>beginner
  - software-product>sap-cloud-application-programming-model
  - software-product>sap-business-technology-platform
  - programming-tool>node-js
time: 20
author_name: Jane Doe
author_profile: https://github.com/janedoe
testedWith:
  "@sap/cds": "10.x"
  node: "22"
placeholders: auto
syncTabs: auto
---

# Build a Cloud-Native Service with SAP Cloud Application Programming Model
<!-- description -->Create and run your first CAP service in Node.js with in-memory data and OData V4 endpoints.

## You will learn
- How to scaffold a CAP project with `@sap/cds-dk`
- How to define a domain model and OData service in CDS

## Prerequisites
- Node.js 22 LTS installed
- ::requires[btp-free-tier-account]{optional}

---

### Scaffold the project {time=5m}

Step 1 content here...

### Define the data model {time=10m}

Step 2 content here...
```

### Frontmatter Checklist

| Field | Required | Rules |
|---|---|---|
| `parser` | **Yes** | Always `v2`. Never use legacy `v1` (`[ACCORDION-BEGIN]`). |
| `primary_tag` | **Yes** | Must exist in `GET https://developers.sap.com/build/tags` (`{ tags: string[] }`). |
| `tags` | **Yes** | Array. First element MUST be `tutorial>beginner`, `tutorial>intermediate`, or `tutorial>advanced`. All tags must exist in `/build/tags`. |
| `time` | **Yes** | Integer minutes for total estimated completion time. |
| `author_name`, `author_profile` | Recommended | Author display name and GitHub profile URL. |
| `auto_validation` | Optional | Set `true` when a `rules.vr` quiz file is present for the tutorial. |
| `video` | Optional | `{ url: "https://www.youtube.com/watch?v=...", title: "..." }` — renders a 16:9 player at the top of Steps. Do not duplicate with an inline `<iframe>`. |
| `testedWith` | Optional | Map of up to 10 tool/version pairs (e.g. `"@sap/cds": "10.x"`). Renders a "Tested with" badge and feeds the freshness detector. |
| `variables` | Optional | Reader-personalized or author-fixed (`value:`, `display: false`) variables substituted via `{{var:name}}`. |
| `placeholders` | Optional | `auto` (detects `<YOUR_...>`, `<MY_...>`, `<UPPERCASE_TOKEN>`) or explicit `[{ token, label }]`. |
| `syncTabs` | Optional | `auto` to auto-sync repeated `Node.js`/`Java`, `Trial`/`Enterprise`, `BAS`/`VS Code` option groups. |

### Introduction & Step Rules

- **Single H1 (`# Title`)** immediately followed by `<!-- description -->Your 1–2 sentence summary.`
- **`## You will learn`** and **`## Prerequisites`** — bullet lists only (no loose paragraphs inside `## Prerequisites`). Both auto-hide when empty.
- **Horizontal rule (`---`)** separates the introduction from the first step.
- **Steps are `### Title` (H3).** Never use H1/H2 inside a step body; avoid H4/H5 as they do not appear in step navigation.
- **Step Pacing & Optional Steps:** Append `{time=5m}` or `{time=2m optional}` to any `### Step` heading. At least one step in a tutorial must remain required.
- **Interactive Checklists:** Standard GFM task lists (`- [ ] Task`) inside a step render as interactive, persisted reader checkboxes with a progress counter.

---

## 3. Modernizing Prose with Directives

When writing or upgrading a tutorial, replace plain bold/text patterns with semantic directives:

### UI Instruction Directives

| Instead of plain Markdown... | Write this directive | Notes |
|---|---|---|
| `Click **Save**` | `Click :ui[Save]{type=button}` | `type` ∈ `button \| field \| tab \| link` |
| `Go to **File** > **New** > **Project**` | `Select :menu[File > New > Project]` | Accepts ` > ` or ` → `; screen-reader friendly |
| `Press Ctrl+S (or Cmd+S on Mac)` | `Press :kbd[Mod+S]` | `Mod` auto-renders `Ctrl` on Win/Linux and `⌘` on macOS |
| `Click the add (+) icon` | `Click :icon[add]{label="Add"}` | Validated against `@ui5/webcomponents-icons` at build time |
| *(Concept worth deeper exploration)* | `:ask[What is a CDS projection?]` | Opens Joule pre-filled with the prompt (≤300 chars) |

### Smart Reference Links & Content Reuse

| Resource | Directive syntax | Behavior |
|---|---|---|
| Another tutorial | `:tutorial[slug]` or `:tutorial[slug]{label="Custom"}` | Links to `/tutorials/<slug>` with completion badge |
| Mission / Group | `:mission[slug]` / `:group[slug]` | Resolves catalog title automatically |
| Prerequisite card | `::requires[slug]` or `::requires[slug]{optional}` | Block card with title, time, and completion status |
| SAP Note | `:note[2471802]` | Links to `https://me.sap.com/notes/2471802` |
| SAP Help Portal | `:help[cap/docs/about-cap]` | Links to `https://help.sap.com/docs/...` |
| API Reference | `:api[cds.ql.SELECT]{lib=cap-node}` | `lib` ∈ `cap-node \| cap-java \| ui5 \| cloud-sdk-js \| cloud-sdk-java` |
| Version badge | `:since[CAP 10]` | Renders an inline version badge |
| Shared snippet | `::include[snippet-name]{param=val}` | Inlines `_snippets/<name>.md` or `shared:<name>` (no `###` headings inside snippets) |
| Inline spoiler | `:spoiler[answer text]` | Blurred until clicked (`\|\|answer text\|\|` in plain text) |

---

## 4. Callouts & Progressive Hints

Use GitHub-style blockquote alerts (or `:::type[Title]` container directives):

| Callout | Collapsible? | When to use |
|---|---|---|
| `> [!NOTE]` / `> [!TIP]` / `> [!IMPORTANT]` | No | Context, shortcuts, or key requirements |
| `> [!WARNING]` / `> [!CAUTION]` | No | Genuine risk of data loss or breaking state |
| `> [!RESULT]` (or `:::result`) | No | Expected output right after an action ("You should see") |
| `> [!DETAILS] Title` / `> [!DETAILS+] Title` | Yes (closed / open) | Long configs or optional deep-dives (**title required**; don't hide a step's only command in a closed callout) |
| `> [!TROUBLESHOOT] Title` (or `:::troubleshoot[Title]`) | Yes (closed) | Common error fixes — also populates the auto-generated Troubleshooting index at the bottom of the tutorial |
| `> [!HINT]` (or `:::hint`) | Yes (progressive) | Multiple hints in one step unlock sequentially |
| `> [!SOLUTION]` (or `:::solution`) | Yes (closed) | Full exercise answer at the end of a step |

---

## 5. Code Blocks, Trees & Walkthroughs

1. **Always specify a language tag** (`cds`, `js`, `ts`, `java`, `abap`, `sql`, `bash`, `yaml`, `json`, `xml`, `html`, `css`).
2. **Console blocks (` ```console ` or ` ```bash {prompt} `):**
   - Prefix commands with `$ `, `> `, `PS> `, or `# `. Unprefixed lines render as dimmed command output, and the Copy button copies **only the commands with prompts stripped**.
3. **Diff & focus comments:**
   - Append `// [!code ++]`, `// [!code --]`, `// [!code focus]`, or `// [!code highlight]` (or `# [!code ++]` in YAML/bash). Removed lines are excluded from copy by default.
4. **Directory trees (` ```tree `):**
   - Use 2-space indent, trailing `/` for folders, leading `+` / `~` / `-` for added/modified/deleted files, and `  # comment` for inline notes.
5. **Interactive code walkthroughs (`:::walkthrough`):**
   - Wrap **one** fenced code block followed by an ordered list where each item starts with `{N}` or `{N-M}` (1-based line numbers within the fence):
   ```markdown
   :::walkthrough
   ```cds
   namespace my.bookshop;
   entity Books {
     key ID : Integer;
     title  : String;
   }
   ```
   1. {1} Declare the namespace
   2. {2-5} Define the `Books` entity and its key
   :::
   ```

---

## 6. Rich Media & Interactive Tables

- **Grouped figures:** `:::figure[Caption text]{width=80% align=center}` wrapping 1+ images (auto-numbered, gallery lightbox).
- **Sized inline images:** `:image[alt]{src=icon.png width=16}` mid-sentence.
- **Before/after image slider:** `::compare{before=old.png after=new.png labels="Before|After"}`.
- **Hotspot callouts on screenshots:** `![Diagram](arch.png){hotspots="1:15%,30% 2:65%,45%"}` followed **immediately** (no blank line) by an ordered list `1. ...`, `2. ...`.
- **Terminal recordings:** `::cast[demo.cast]{rows=24 cols=80 speed=1.2}` (asciicast v2, ≤2 MB).
- **Diagrams:** `::diagram[arch.svg]{alt="Required accessible description" caption="Optional" src-dark="arch-dark.svg"}` (`alt` is mandatory — build fails without it).
- **Interactive tables:** Place `{.sortable .filterable .sticky}` on the line immediately after a Markdown table.

---

## 7. Authoring Aids (QA-Only Annotations)

- **Author notes:** `%% @reviewer: check screenshot %%` (inline) or a block fenced by `%%` lines. Rendered as visible callouts on `/tutorials-qa/*`, stripped completely on PROD. Remove before promoting to PROD.
- **QA-only blocks:** `:::qa-only[Reason]` ... `:::` — rendered on QA, stripped on PROD. Never put `###` step headings inside `:::qa-only` (it would shift step numbers between QA and PROD).

---

## 8. Pre-PR Validation & Lint Workflow

Before opening a PR, run through these checks:

1. **Verify tags against the live taxonomy:**
   ```bash
   curl -fsSL https://developers.sap.com/build/tags | jq '.tags'
   ```
2. **Check for structural & markdown lint issues:**
   - Single `# H1` followed by `<!-- description -->`.
   - Every numbered list item `2.`, `3.` is flush with its originating `1.` (do not indent `2.` by 2+ spaces under `1.`, which triggers `indented-numbered-list-item`).
   - No deprecated CLI commands in shell fences:
     - `cf push --hostname` / `--no-hostname` / `--no-route` → use `routes:` / `no-route: true` in `manifest.yml`
     - `cds serve --in-memory` / `cds run` → use `cds watch`
     - `npm install --save` → `npm install <pkg>`
     - `npm install -g @sap/cds` → `npm install -g @sap/cds-dk`
   - All `[OPTION BEGIN [...]]` and `[BRANCH_BEGIN ...]` blocks have matching `[OPTION END]` / `[BRANCH_END]`.
   - Every `{{var:name}}` token matches a declared entry in `variables:`.
   - Every image path is relative and exists on disk in `<slug>/`.
3. **If inside a `tutorials-ims` checkout**, run the real parser & linter:
   ```bash
   npx tsx scripts/lint-tutorial-markdown.ts <slug>
   ```
