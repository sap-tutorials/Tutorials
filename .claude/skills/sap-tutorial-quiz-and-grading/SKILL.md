---
name: sap-tutorial-quiz-and-grading
description: "Author and maintain SAP tutorial validation files (rules.vr) in sap-tutorials/<repo> (single-repo topics) or sap-tutorials/<repo>-Contribution (topics not yet migrated) — including single/multiple-choice quizzes, AI-graded free-text answers (###Grading: ai-judged), build-time AI-generated quizzes ([AUTOAUTHOR_*] and [AUTOAUTHOR_VIDEO_*]), domain [GRADING_CONTEXT], [CODECHECK_N] code grading, and [ASSERT_N] automated verification specs."
---

# SAP Tutorial Quiz, AI Grading & Verification Author (`rules.vr`)

Use this skill when adding or updating quizzes, AI-graded free-text questions,
build-time auto-authored questions, code checks, or automated step assertions
for an SAP tutorial.

## 1. Where `rules.vr` Lives & How It Connects

- **Single-Repo Authoring (`#1729` — migrated topic repos, starting with `developer-advocates`):**
  - **File path:** `sap-tutorials/<repo>/tutorials/<slug>/rules.vr` (right next to `<slug>.md` in the public repository).
  - **How answers stay hidden:** All quiz validation (`single-choice`, `multiple-choice`, `exact-match`, `alpha-only`, and `ai-judged`) runs **server-side** (`POST /content/validate-rule` and `POST /api/validate-answer`). Reference answers are never shipped in the page HTML.
  - **Editing on GitHub / PR branch (same-repo branches & Git worktrees only — no forks):** Authors mark `[x]`, write a cleartext `###Match` answer (on the line(s) below `###Match`), or write `###ReferenceSolution` (under `[CODECHECK_N]`) on a same-repo PR branch (including branches created in a linked Git worktree). The repo's `tutorial-pr.yml` workflow (or SAGE via `AuthorService.saveRulesVrAnswers`) pushes the secrets to HANA (`TutorialValidationRules`, `ValidateAnswerSpecs`, `CodeCheckSpecs`) and rewrites `[x]` → `[ ]` + `@stored-in-ims`, `###Match` → `@stored-in-ims`, and `###ReferenceSolution` → `@stored-in-ims` on the branch before merge (#3421). Fork PRs cannot run answer sync and fail the `Fork PR Guard` status check if they contain cleartext answers (#3449).
  - **Editing question or goal text later:** Leave `@stored-in-ims` untouched when editing `[CODECHECK_N]` goal/hints; for `[VALIDATE_N]` questions, re-mark `[x]` or write the cleartext `###Match` (or edit via SAGE) whenever you change question wording, options, or step order (#3422).
  - **Round-trip viewing/editing:** SAGE and `AuthorService.hydrateRulesVr(slug, rulesVrContent)` hydrate the live `[x]`, `###Match`, and `###ReferenceSolution` values from HANA whenever the tutorial's owner (or an `Admin` on `AuthorService`) wants to view or edit stored answers (#3423).
- **Legacy Dual-Repo Fallback (unmigrated repos):**
  - `sap-tutorials/<repo>-Contribution/tutorials/<slug>/rules.vr` — `fetchRulesVr()` checks the public `<repo>` first (when enabled) and automatically falls back to `<repo>-Contribution`.
- **Tutorial frontmatter link:** Set `auto_validation: true` in the tutorial's `<slug>.md` frontmatter whenever a `rules.vr` file is present.
- **Step numbering:** In `[VALIDATE_N]`, `[AUTOAUTHOR_N]`, `[CODECHECK_N]`, and `[ASSERT_N]`, **`N` is the 1-based step number** (counting `###` H3 headings in `<slug>.md`). Keep `N` in sync if steps are added, removed, or reordered.

---

## 2. Choosing the Right Validation Mechanism

| Goal | Marker in `rules.vr` | Graded where? |
|---|---|---|
| Radio-button quiz (1 correct option) | `[VALIDATE_N]` + `###Rule` = `single-choice` | Server-side deterministic (`POST /content/validate-rule`) |
| Checkbox quiz (1 or more correct options) | `[VALIDATE_N]` + `###Rule` = `multiple-choice` | Server-side deterministic (`POST /content/validate-rule`) |
| Exact string / token check (e.g. CLI output, status code) | `[VALIDATE_N]` + `###Rule` = `exact-match` or `alpha-only` | Server-side deterministic (`POST /content/validate-rule`) |
| Open-ended conceptual or explanation question | `[VALIDATE_N]` + `###Rule` = `exact-match` + `###Grading` = `ai-judged` (or `###Rule` = `regex` / `regex-begins-with`) | Server-side AI Core (`POST /api/validate-answer`, `pass` / `partial` / `fail`) |
| Auto-generate quizzes from step Markdown at build time | `[AUTOAUTHOR_N]` or `[AUTOAUTHOR_ALL]` (optional `:mcq` or `:text`) | Synthesized at build time |
| Auto-generate quizzes from a YouTube video transcript | `[AUTOAUTHOR_VIDEO_N url=...]` or `[AUTOAUTHOR_VIDEO_ALL url=...]` | Synthesized at build time |
| Grade learner-submitted source code against a goal | `[CODECHECK_N]` | Server-side AI Core (`POST /api/codecheck`) |
| Executable CLI / HTTP / file verification (powers `verify.sh` in `/content/tutorials/<slug>/skill`) | `[ASSERT_N]` (`cmd` \| `http` \| `file`) | Bundled into downloadable `verify.sh` |

---

## 3. Hand-Authored Quizzes (`[VALIDATE_N]`)

You can place one or more `[VALIDATE_N]` blocks for the same step `N` (subsequent blocks in the same step automatically get IDs `validate-N-1`, `validate-N-2`, etc.).

### 3.1 Single-Choice (Radio)

```text
[VALIDATE_1]
###Rule
single-choice

###Question
Which annotation restricts a CAP service to signed-in users?

###Match
[ ] @restrict
[x] @requires: 'authenticated-user'
[ ] @readonly
[ ] @cds.persistence.exists
[VALIDATE_1]
```

### 3.2 Multiple-Choice (Checkboxes — Multiple Correct Answers)

```text
[VALIDATE_2]
###Rule
multiple-choice

###Question
Which two protocols are served by default by CAP 10 Java Application Services?

###Match
[x] OData V4
[x] OData V2
[ ] GraphQL
[ ] REST
[VALIDATE_2]
```

- Both `[x]` / `[X]` (correct) and `[ ]` / `[]` (distractor) are recognized.

### 3.3 Exact-Match Text vs. AI-Judged Free-Text

**Deterministic exact-match:**
```text
[VALIDATE_3]
###Rule
exact-match

###Question
What HTTP status code is returned when `CONTENT_API_KEY` is missing?

###Match
401
[VALIDATE_3]
```

**AI-judged free-text (`###Grading: ai-judged`):**
Use when the learner writes a short explanation in their own words. The reference answer under `###Match` is **stripped from the public HTML/JSON** and stored only server-side in `ValidateAnswerSpecs`, with automatic answer-leak redaction (`redactReferenceLeaks`).

```text
[VALIDATE_4]
###Rule
exact-match

###Grading
ai-judged

###Question
In your own words, why should you never select a HANA BLOB column alongside metadata in a single CDS QL query?

###Match
HANA LOB locators expire across transaction or query boundaries; selecting BLOBs separately via raw db.run() avoids locator expiration errors.
[VALIDATE_4]
```

> **Never combine `###Grading: ai-judged` with `single-choice` or `multiple-choice`.** The AI grader is for free-text responses only and rejects MCQ option submissions at runtime.
> Note: Legacy `###Rule` values `regex` and `regex-begins-with` are also automatically routed to the server-side AI grader.

---

## 4. Build-Time AI-Authored Quizzes (`[AUTOAUTHOR_*]`)

Let the build pipeline synthesize quiz questions automatically (cached in `.tutorial-cache/<slug>.ai-quiz-cache.json`):

```text
# Generate both MCQ and free-text questions for every step that lacks a hand-authored [VALIDATE_N]:
[AUTOAUTHOR_ALL]

# Or restrict to MCQ-only or text-only across the tutorial:
[AUTOAUTHOR_ALL:mcq]
[AUTOAUTHOR_ALL:text]

# Or target specific steps only:
[AUTOAUTHOR_2:mcq]
[AUTOAUTHOR_5:text]

# Or generate from a YouTube video's captions/transcript:
[AUTOAUTHOR_VIDEO_3:mcq url=https://www.youtube.com/watch?v=6WY70LyLS1c]
[AUTOAUTHOR_VIDEO_ALL url=https://youtu.be/6WY70LyLS1c]
```

**Precedence rule:** A hand-authored `[VALIDATE_N]` on step `N` **always wins** over `[AUTOAUTHOR_N]` or `[AUTOAUTHOR_ALL]` for that step. If a YouTube video has no captions, the video quiz is gracefully skipped without failing the build.

---

## 5. Focusing the AI Grader (`[GRADING_CONTEXT]`)

Add **at most one** `[GRADING_CONTEXT]` block per `rules.vr` to give domain context to all AI-graded questions, code checks, and challenges in the tutorial:

```text
[GRADING_CONTEXT]
###Domain
This tutorial teaches building n8n workflows in Joule Studio. Submissions are
the exported workflow JSON or short explanations of node wiring.
###GradingCriteria
A valid workflow starts with a Trigger node, connects nodes via the connections
map, and ends with the requested action. Node names are flexible; wiring is not.
###CommonMistakes
Learners often paste disconnected nodes, omit the trigger, or confuse node labels
with technical node types.
```

> **Security rule:** `[GRADING_CONTEXT]` is guidance for the grader, **not** an answer key. Never put literal reference answers inside `[GRADING_CONTEXT]` (it is not covered by reference-leak redaction). Put reference answers in `###Match` or `###ReferenceSolution`.

---

## 6. AI Code Checks (`[CODECHECK_N]`)

Lets learners paste code in step `N` and get structured AI feedback (`pass` / `partial` / `fail`, suggestions, and correct aspects). `###ReferenceSolution` stays server-side in `CodeCheckSpecs`: in single-repo topics it is stripped to `@stored-in-ims` on PR branches so it is neither readable on GitHub `main` nor shipped to the browser (#3421).

```text
[CODECHECK_3]
###Goal
Define a read-only `Books` entity projection on `my.bookshop.Books` inside `CatalogService` and require authenticated users.
###Language
cds
###Hints
- Annotate the service with `@requires: 'authenticated-user'`
- Use `@readonly entity Books as projection on my.Books;`
###ReferenceSolution
using { my.bookshop as my } from '../db/schema';

@requires: 'authenticated-user'
service CatalogService {
  @readonly entity Books as projection on my.Books;
}
```

### 6.1 Opt-In File Upload on `[CODECHECK_N]` (Default OFF)

By default, `[CODECHECK_N]` renders only the paste textarea. To let learners upload a UTF-8 text file (up to 20 KB total, scanned via SAP BTP Malware Scanning before AI grading), opt in explicitly with `###AllowFileUpload` (single/any file) or `###Files` (one or up to 5 expected relative file paths):

```text
[CODECHECK_4]
###Goal
Define the `Books` entity in `db/schema.cds` and expose it read-only in `srv/cat-service.cds`.
###Language
cds
###AllowFileUpload
true
###Files
- db/schema.cds (required)
- srv/cat-service.cds (required)
- srv/cat-service.js (optional)
```

- Adding `###Files` automatically enables `allowFileUpload` and displays an expected-files checklist in the UI.
- Omitting both `###AllowFileUpload` and `###Files` keeps the step strictly paste-only (both in the UI and enforced server-side on `POST /api/codecheck`).

---

## 7. Automated Step Assertions (`[ASSERT_N]`)

`[ASSERT_N]` blocks define machine-executable checks for step `N`. When a user or agent downloads the tutorial as a skill (`GET /content/tutorials/<slug>/skill`), the platform compiles these into an executable `verify.sh` script!

Three assertion types are supported (`cmd`, `http`, `file`), and a single step can have multiple `[ASSERT_N]` blocks:

```text
[ASSERT_2]
###Type
file
###Path
db/schema.cds
###Expect
contains
###Match
entity\s+Books

[ASSERT_3]
###Type
cmd
###Run
npx cds compile db/schema.cds
###Expect
exit 0
###Match
Books

[ASSERT_4]
###Type
http
###Method
GET
###Path
/odata/v4/catalog/Books
###Expect
status 200
###Match
"value"\s*:
```

### `[ASSERT_N]` Required Sections by Type

| `###Type` | Required sections | Optional section |
|---|---|---|
| `cmd` | `###Run` (command), `###Expect` (`exit <int>`) | `###Match` (regex matched against stdout/stderr) |
| `http` | `###Method` (`GET\|POST\|PUT\|PATCH\|DELETE\|HEAD`), `###Path` (`/path`), `###Expect` (`status <int>`) | `###Match` (regex matched against response body) |
| `file` | `###Path` (relative file path), `###Expect` (`exists` or `contains`; `contains` requires `###Match`) | `###Match` (regex matched against file contents) |
