---
name: sap-blog-to-tutorial
description: "Convert an existing online blog post (SAP Community, Medium, Dev.to, GitHub Pages, or local HTML/Markdown) with images into a hands-on SAP developer tutorial (v2 parser) for developers.sap.com. Downloads and localizes remote images into tutorials/<slug>/, restructures narrative prose into outcome-driven timed ### steps with v2 directives and callouts, validates frontmatter tags against /build/tags, applies approved SAP product naming, optionally scaffolds rules.vr, and prepares a single-repo Pull Request. Use when an author asks to convert a blog post to a tutorial, turn an SAP Community blog into a tutorial, or adapt an article URL for developers.sap.com."
---

# Convert a Blog Post to an SAP Developer Tutorial

Use this skill when an author already wrote an online blog post (for example on
[SAP Community](https://community.sap.com), Medium, Dev.to, Hashnode, a personal
blog, or a local HTML/Markdown draft) with images and wants to convert it into a
hands-on, `parser: v2` SAP developer tutorial for
[developers.sap.com](https://developers.sap.com).

> **Companion skills:** Load [`sap-tutorial-author`](../sap-tutorial-author/SKILL.md)
> for full v2 directive syntax and [`sap-tutorial-freshness-upgrade`](../sap-tutorial-freshness-upgrade/SKILL.md)
> for Tranche 1 & 2 SAP product naming and CLI deprecation rules. When scaffolding
> `rules.vr` in a single-repo or `-Contribution` workspace, also load
> `sap-tutorial-quiz-and-grading` (installed under `.claude/skills/` in those repos).

---

## Global Guardrails

- **Never push directly to `main`/`master`.** Always create a feature branch (or a linked Git worktree) inside `sap-tutorials/<repo>` and open a Pull Request. **Do not fork if you have write access** (#3449); external community contributors without write access may open a Markdown-only fork PR.
- **No external hotlinked images.** Every image referenced in the tutorial MUST be downloaded locally into `tutorials/<slug>/` and referenced with a relative path (`![Descriptive alt text](01-step-name.png)`). Never leave `https://community.sap.com/...`, `https://miro.medium.com/...`, or `https://github.com/...` image URLs in `<slug>.md`.
- **Rights & privacy check.** Confirm the author owns or has permission to republish the blog text and screenshots under the repository's license, and flag any screenshot containing personal emails, API keys, tenant IDs, or private internal URLs for redaction.
- **Stop for human review before committing or opening a PR.** Always draft locally, print the Phase A review report, and wait for explicit confirmation before committing or running `gh pr create`.

---

## Phase A — Fetch, Convert & Validate Locally

### Step 1 — Gather Inputs & Check Slug Availability

Collect (or confirm defaults for):
1. **Source:** Public blog URL (or local `.html` / `.md` file path if the post is behind auth/paywall or still unpublished).
2. **Target repository:** `sap-tutorials/<topic-repo>` (detect single-repo vs legacy `-Contribution` by checking whether `.github/workflows/tutorial-pr.yml` exists).
3. **Slug:** Lowercase `[a-z0-9-]`, under 50 characters, verb/topic-focused (e.g. `cap-odata-custom-handler`). Check global uniqueness before creating files:
   ```bash
   # Anonymous availability check against active published slugs (no match = available):
   curl -fsSL https://developers.sap.com/content/hashes | jq --arg s "<slug>" 'has($s)'
   ```
   *(If connected to the authenticated SAP Developers MCP or SAGE, you can also call `check_slug_available` / `AuthorSageService.isSlugAvailable`.)*
4. **Author metadata:** `author_name` and `author_profile` (`https://github.com/<handle>`).

### Step 2 — Fetch the Blog Post & Extract Content + Images

1. Fetch the page HTML (or read the local file):
   ```bash
   curl -fsSL -A "Mozilla/5.0" "<blog-url>" -o /tmp/blog-source.html
   ```
   - If the URL returns 401/403, a bot challenge, or client-side JS shell with no article body (common on some gated blogs), ask the author to save the page as HTML ("Save Page As → Webpage, HTML Only") or paste/export the Markdown and provide the local file path.
2. Parse out the **article body only** — discard site navigation, comment threads, author bio cards, cookie banners, share widgets, and related-post sidebars.
3. Inventory every **content asset**:
   - **Images:** Collect `src`, `data-src`, `data-original`, or highest-resolution `srcset` URL for every `<img>` inside the article body, along with its `alt` text and nearby `<figcaption>`. Skip 1×1 tracking pixels, author avatars, badge icons, and inline emoji SVGs.
   - **Code blocks:** Preserve exact indentation and detect the programming language (`cds`, `js`, `ts`, `java`, `abap`, `sql`, `bash`, `console`, `yaml`, `json`, `xml`, `html`, `css`).
   - **Embedded videos:** If the blog embeds a YouTube or Vimeo video as an intro/walkthrough, note its URL so you can offer to place it in `video:` frontmatter (instead of an inline `<iframe>`).
   - **Links & references:** Preserve official SAP Help Portal links (upgrade to `:help[...]` where clean), SAP Notes (`:note[...]`), `SAP-samples` repos, and the original blog URL for closing attribution.

### Step 3 — Download, Verify & Localize Every Image

Create `tutorials/<slug>/` and download every content image with sequential, descriptive, lowercase filenames (`01-project-scaffold.png`, `02-btp-destination.png`, etc.):

```bash
mkdir -p "tutorials/<slug>"
# For each extracted image URL (preserve true extension: .png, .jpg, .webp, .svg, .gif):
curl -fsSL -A "Mozilla/5.0" "<image-url>" -o "tutorials/<slug>/01-descriptive-name.png"
```

After downloading, **verify every saved file**:
1. Confirm the file is non-empty and actually an image (not an HTML error/login page saved with a `.png` extension!):
   ```bash
   file tutorials/<slug>/*
   ```
   *(On Windows PowerShell without `file`, inspect the first magic bytes: PNG `\x89PNG`, JPEG `\xFF\xD8\xFF`, GIF `GIF8`, WebP `RIFF`, SVG `<svg`.)*
2. Record any failed download (403/404/hotlink-blocked) in the **Review Flags** list so the author can save that screenshot manually into `tutorials/<slug>/`.
3. Audit filenames and references:
   - Reference every image using a **relative filename**: `![Meaningful description](01-descriptive-name.png)`.
   - Never reuse generic blog filenames like `image.png`, `Screenshot 2026-01-04 at 10.12.33.png`, or CDN hash strings.
   - Wrap captioned or paired screenshots in `:::figure[Caption text]{width=90% align=center}` … `:::`.
   - Flag any screenshot that might contain personal email addresses, S-user/I-user IDs, trial subaccount GUIDs, or credentials for author inspection.

### Step 4 — Scope & Restructure Narrative Blog → Hands-On Tutorial (`parser: v2`)

Blog posts are usually written as **first-person narrative stories** ("Last week I tried X and ran into Y…"). SAP developer tutorials are **hands-on, outcome-driven, 10–30 minute guides** written in **second-person imperative voice**.

1. **Check total scope (10–30 min target):**
   - If the blog post covers 3–8 focused hands-on steps (10–30 min), convert it into **one tutorial**.
   - If the blog post is a 60+ minute end-to-end series, **propose splitting** it into 2–4 sequential tutorials (linked via `requires:` / `:tutorial[...]` and grouped into a Group) before writing, and confirm with the author which slice to draft first.
2. **Rewrite the introduction** (exact required order):
   - Single `# <Imperative Verb-Led Title>` (e.g. `# Build a Custom OData V4 Handler in CAP`, not `# My Thoughts on Custom Handlers`)
   - `<!-- description -->` on the **very next line** (1–2 crisp sentences for search cards)
   - `## You will learn` — 2–5 concrete bullet outcomes
   - `## Prerequisites` — **contiguous bullet list only** (no loose prose paragraphs!). Pull forward any accounts, tools, SDK versions, or sample repos mentioned later in the blog.
   - Horizontal rule `---`
3. **Transform sections into timed `###` steps:**
   - Every step is an **`###` (`H3`) heading** with `{time=Xm}` (or `{time=Xm optional}` for bonus/deep-dive sections; at least one step must be required).
   - Never use `#` or `##` inside steps; avoid `####`/`#####` headings (they do not appear in the step TOC).
   - Convert narrative prose ("First I opened BAS and clicked Save…") into clear numbered instructions (`1.`, `2.`, `3.` kept flush at column 0 — never indent `2.` under `1.`).
   - **Keep the blog's best "why" insights!** Put architectural rationale, lessons learned, and gotchas into concise prose, `> [!NOTE]` / `> [!TIP]`, or `> [!TROUBLESHOOT] <Symptom>` callouts rather than deleting them.
   - Add `> [!RESULT]` callouts after key actions so learners know how to verify each step succeeded.
   - Add a closing note or brief reference linking back to the original blog post for readers who want extra background commentary.

### Step 5 — Modernize with v2 Directives, Code Blocks & SAP Naming

Apply the platform's v2 authoring standards (full reference in `sap-tutorial-author`):

| Blog pattern | Tutorial v2 upgrade |
|---|---|
| `Click **Create**` / `open the **Overview** tab` | `Click :ui[Create]{type=button}` / `open the :ui[Overview]{type=tab} tab` |
| `Go to File > New > Project` | `Select :menu[File > New > Project]` |
| `Press Ctrl+S (Cmd+S on Mac)` | `Press :kbd[Mod+S]` |
| Mixed terminal command + output | ```` ```console ```` with `$ ` / `PS> ` prompts (Copy button copies commands only) |
| Long annotated code listing | `:::walkthrough` with `{N}` / `{N-M}` line callouts |
| Project folder layout | ```` ```tree ```` with `+`/`~`/`-` file markers |
| Hardcoded user/tenant/host values | `<YOUR_SUBACCOUNT>`, `<YOUR_APP_NAME>` + `placeholders: auto` in frontmatter |
| Blog tips, warnings, gotchas, expected output | `> [!TIP]`, `> [!WARNING]`, `> [!TROUBLESHOOT] Title`, `> [!RESULT]`, `> [!DETAILS] Title` |
| Comparison / summary tables | Append `{.sortable .filterable}` on the line immediately after the table |

Then run a **freshness & naming pass** (full rules in `sap-tutorial-freshness-upgrade`):
- Replace deprecated CLI flags (`cf push --hostname/--no-route`, `cds serve --in-memory`, `npm install --save`, `npm install -g @sap/cds` → `@sap/cds-dk`).
- Check SAP product & service names against Tranches 1 & 2 and the live **SAP Naming Center** (`lookup_sap_term` on `/mcp/search` or `GET https://developers.sap.com/build/glossary`), keeping literal UI labels and technical identifiers intact.
- Add `testedWith:` in frontmatter for verified tool/SDK versions (e.g. `"@sap/cds": "10.x"`, `node: "22"`).

### Step 6 — Validate Frontmatter & Live `/build/tags`

Query the live taxonomy — **never guess tag strings**:

```bash
curl -fsSL https://developers.sap.com/build/tags | jq '.tags[] | select(contains("<keyword>"))'
```

Confirm all required frontmatter keys:
- `parser: v2`
- `primary_tag`: exact match from `/build/tags`
- `tags`: array starting with `tutorial>beginner`, `tutorial>intermediate`, or `tutorial>advanced`; every tag verified in `/build/tags`
- `time`: integer minutes (matching the sum of `{time=Xm}` step estimates)
- `author_name` and `author_profile`
- `auto_validation: true` **only** if `rules.vr` is created in Step 7
- Optional: `testedWith`, `placeholders: auto`, `syncTabs: auto`, `video`

### Step 7 — Offer a Starter Quiz (`rules.vr`)

Ask the author whether to add validation (`rules.vr`):
- Hand-authored `[VALIDATE_N]` (`single-choice`, `multiple-choice`, `exact-match`, or `###Grading: ai-judged`)
- `[AUTOAUTHOR_ALL]` (build-time AI-generated quizzes)
- `[CODECHECK_N]` or `[ASSERT_N]` (for runnable CLI/HTTP/file checks)
- Or skip for now (`auto_validation` omitted/`false`)

Place `rules.vr` according to repo mode:
- **Single-Repo** (`.github/workflows/tutorial-pr.yml` present): `tutorials/<slug>/rules.vr` alongside `<slug>.md`. Write real `[x]` / cleartext `###Match` on your PR branch — `tutorial-pr.yml` (or SAGE) syncs secrets to HANA and rewrites them to `@stored-in-ims` automatically before merge.
- **Legacy Dual-Repo**: `sap-tutorials/<repo>-Contribution/tutorials/<slug>/rules.vr` (never in the public source repo).

### Step 8 — Pre-PR Lint & Phase A Review Report (STOP for Confirmation)

Check before presenting the draft:
- [ ] Folder & filename match `tutorials/<slug>/<slug>.md` (lowercase `[a-z0-9-]`)
- [ ] Single `# H1`, `<!-- description -->` on the next line, `## You will learn`, contiguous bullet `## Prerequisites`, `---`, timed `###` steps
- [ ] Every image exists locally in `tutorials/<slug>/`, is a verified image file (not HTML), and uses a relative path
- [ ] Zero external hotlinked image URLs remain
- [ ] Every numbered list item `2.`, `3.` is flush with `1.`
- [ ] Every code fence has a language tag; no deprecated CLI flags
- [ ] `primary_tag` and all `tags` verified against `/build/tags`
- [ ] If inside a `tutorials-ims` checkout, run `npx tsx scripts/lint-tutorial-markdown.ts <slug>` (or run **Sage: Validate Tutorial** in VS Code)

Print a concise **Phase A Draft Report** listing:
1. Files created (`tutorials/<slug>/<slug>.md`, downloaded images, optional `rules.vr`)
2. Images downloaded cleanly vs. any failed/skipped URLs needing manual save
3. Any screenshots flagged for PII/credential redaction
4. Verified tags & estimated time
5. Any blog sections adapted, condensed, or flagged for follow-up tutorials

**STOP and wait for the author's explicit confirmation** before committing or opening a Pull Request.

---

## Phase B — Branch, Commit & Open Pull Request (After Confirmation)

### Single-Repo Topics (`.github/workflows/tutorial-pr.yml` present — preferred)

1. Ensure you are on a fresh same-repo feature branch (or linked Git worktree — do not fork if you have write access):
   ```bash
   git fetch origin
   git switch -c feat/<slug> origin/main
   # Or, for parallel work / AI agent sessions using a Git worktree:
   # git worktree add --no-track ../wt-<slug>/<repo> -b feat/<slug> origin/main
   ```
2. Stage, commit, push, and open the Pull Request:
   ```bash
   git add tutorials/<slug>/
   git commit -m "feat(<slug>): convert blog post to v2 tutorial"
   git push -u origin feat/<slug>
   gh pr create --base main \
     --title "Add <slug> tutorial (adapted from blog post)" \
     --body "Converts blog post (<blog-url>) into a parser: v2 SAP developer tutorial with localized images and validated /build/tags metadata."
   ```
3. **Post-PR reminder:**
   - Wait ~30–90 seconds for `.github/workflows/tutorial-pr.yml` to sync any `rules.vr` secrets (`@stored-in-ims`) and post the `/tutorials-qa/<slug>` preview comment.
   - Run `git pull --rebase` locally if `sap-tutorials-bot` pushed a rules sync commit.
   - Request peer review **after** the bot commit lands, verify `/tutorials-qa/<slug>`, and publish via **Squash and merge**.

### Legacy Dual-Repo Topics (no `tutorial-pr.yml`; companion `<repo>-Contribution` exists)

1. Branch from `origin/main` in `sap-tutorials/<repo>-Contribution` (not the public repo), commit `tutorials/<slug>/<slug>.md`, localized images, and optional `tutorials/<slug>/rules.vr`, and open a PR against `main` to preview at `/tutorials-qa/<slug>`.
2. After QA verification, promote `<slug>.md` and images (never `rules.vr`) to PROD using the `tutorial-qa-to-prod` skill in the `-Contribution` repository.
