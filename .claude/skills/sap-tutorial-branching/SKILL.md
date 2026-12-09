---
name: sap-tutorial-branching
description: Design and author multi-path SAP tutorials and missions — choosing between OS-conditional OPTION blocks, Synced Option Tabs (sync=runtime|account|ide), in-tutorial Branch Groups ([BRANCH_BEGIN ...]), step Skip-Runs (skipIf), and branched missions. Use when a tutorial has alternative tracks (Node.js vs Java, HANA vs PostgreSQL, Windows vs macOS vs Linux vs BAS, Trial vs Enterprise) or skippable prerequisite steps.
---

# SAP Tutorial Branching, Synced Tabs & OS Variants

Use this skill when a tutorial or mission needs to adapt to the learner's
operating system, technology stack, account tier, or prior completions.

## 1. Decision Matrix: Which Multi-Path Feature Should You Use?

| Scenario | Feature to use | Scope | Affects step count/numbering? |
|---|---|---|---|
| Commands or paths differ by reader OS (`Windows`, `macOS`, `Linux`, `BAS`) within a step | **OS-conditional OPTION blocks** (`[OPTION BEGIN [Windows]]`) | Global OS picker bar (persisted across tutorials) | No — inside a single `###` step |
| A technology/tier choice (`Node.js` vs `Java`, `Trial` vs `Enterprise`, `BAS` vs `VS Code`) repeats across multiple steps | **Synced Option Tabs** (`[OPTION BEGIN [Node.js] sync=runtime]` or `syncTabs: auto`) | Page-level picker bar + URL `?runtime=Java` (persisted) | No — inside each `###` step |
| A one-off choice inside a single step (`JSON` vs `XML`) | **Generic OPTION blocks** (`[OPTION BEGIN [JSON]]`) | Local tab strip on that step only | No |
| Learners take a multi-step fork (e.g. Step 4a + 4b for HANA Cloud vs Step 4a + 4b for PostgreSQL) before rejoining at Step 5 | **In-tutorial Branch Groups** (`[BRANCH_BEGIN group="..." key="..." label="..."]`) | Segmented picker above parent step + AI recommendation | Parent `###` step holds `###` sub-steps per branch |
| A single setup step can be skipped if the learner already finished another tutorial/mission | **Step Skip-Run** (`<!-- skipIf: "completed:<slug>" -->`) | Banner on that step (`[Skip ahead]` / `[Read anyway]`) | No |
| Learners choose 1 of N whole tutorials inside a Mission | **Branched Mission alt-groups** | Mission page + navigator | Mission-level |

---

## 2. OS-Conditional Content (`Windows` / `macOS` / `Linux` / `BAS`)

Wrap OS-specific instructions inside a step using `[OPTION BEGIN [<label>]]` … `[OPTION END]`.
When a tutorial has **≥ 2 distinct canonical OS labels**, the platform automatically wires a global OS picker at the top of the page and auto-detects the reader's OS (including SAP Business Application Studio).

| Canonical OS | Recognized label variants |
|---|---|
| **Windows** | `Windows`, `Win`, `Win32`, `Win64` |
| **macOS** | `macOS`, `MacOS`, `Mac OS`, `Mac`, `OS X`, `Darwin` |
| **Linux** | `Linux`, `Ubuntu`, `Debian`, `Fedora`, `Unix` |
| **BAS** | `BAS`, `Business Application Studio`, `SAP BAS` |

Combined labels like `[OPTION BEGIN [Mac and Linux]]` or `[OPTION BEGIN [macOS & Linux]]` match both macOS and Linux.

```markdown
[OPTION BEGIN [Windows]]
```console
PS> Set-Location "$HOME\projects"
```
[OPTION END]

[OPTION BEGIN [Mac and Linux]]
```console
$ cd ~/projects
```
[OPTION END]

[OPTION BEGIN [BAS]]
```console
$ cd /home/user/projects
```
[OPTION END]
```

- **Missing OS note:** If a step omits one of the OSes (e.g. BAS), readers who pick BAS see *"No BAS instructions for this step."* Include all applicable OS variants or keep OS-agnostic steps outside OPTION blocks.
- **Disambiguating non-OS tabs (`osOverrides`):** If a step has tabs like `Linux` and `Windows` that are about target container images rather than the reader's workstation OS, override auto-detection in frontmatter using the slugified step heading:
  ```yaml
  osOverrides:
    step-3-choose-container-image: regular   # regular | os
  ```
- **Inline keyboard shortcuts:** For simple shortcut differences, don't duplicate the whole paragraph in OPTION blocks — use `:kbd[Mod+Shift+P]` in prose instead.

---

## 3. Synced Option Tabs (`sync=<key>` & `syncTabs: auto`)

When the same non-OS choice repeats across multiple steps, sync them so the reader chooses once:

### Built-in Preset Keys

| `sync=` key | Canonical values | Recognized aliases |
|---|---|---|
| `runtime` | `Node.js`, `Java` | `Node`, `CAP Node.js`, `CAP Java`, `Spring` → `Java` |
| `account` | `Trial`, `Enterprise` | `Pay-As-You-Go`, `PAYG` → `Enterprise` |
| `ide` | `BAS`, `VS Code` | `Business Application Studio` → `BAS` |

### Explicit annotation (put `sync=<key>` on the first block of each group)

```markdown
[OPTION BEGIN [Node.js] sync=runtime]
Run `cds watch` to start the Node.js server.
[OPTION END]
[OPTION BEGIN [Java] sync=runtime]
Run `mvn spring-boot:run` to start the Java server.
[OPTION END]
```

### Automatic classification (`syncTabs: auto`)

Add `syncTabs: auto` to frontmatter to automatically sync all option groups whose labels match a built-in preset.

### Custom sync keys (`syncGroups` frontmatter)

```yaml
syncGroups:
  db:
    label: Database
    values: [HANA Cloud, PostgreSQL]
```

Then annotate option blocks with `[OPTION BEGIN [HANA Cloud] sync=db]`. Readers can also deep-link a choice via `?db=PostgreSQL` or `?runtime=Java`.

---

## 4. In-Tutorial Branch Groups (`[BRANCH_BEGIN ...]` / `[BRANCH_END]`)

Use when alternative paths require **their own sequence of `###` sub-steps** before rejoining the main tutorial flow.

```markdown
### 4. Deploy the database

Choose the database runtime your team uses.

[BRANCH_BEGIN group="deployment" key="hana" label="SAP HANA Cloud" condition="profile.deployment == 'cloud'"]

### 4a. Provision SAP HANA Cloud

Create an SAP HANA Cloud instance in your subaccount...

### 4b. Bind the HDI container

Run `cf bind-service my-app my-hana`...

[BRANCH_END]

[BRANCH_BEGIN group="deployment" key="postgres" label="PostgreSQL"]

### 4a. Provision PostgreSQL

Create a PostgreSQL instance...

### 4b. Configure credentials

Update `default-env.json`...

[BRANCH_END]

### 5. Verify the deployment
```

### Strict Rules for `[BRANCH_BEGIN]` (Build Enforced)

1. **Parent step:** An `###` H3 heading MUST immediately precede the first `[BRANCH_BEGIN]` of a group (it becomes the parent step).
2. **Consecutive siblings:** All `[BRANCH_BEGIN ...]` blocks sharing a `group="..."` MUST be consecutive with **no prose, headings, or fences between `[BRANCH_END]` and the next `[BRANCH_BEGIN]`** (intervening content splits them into separate groups and fails validation).
3. **Required attributes:** `group="..."` (letters, digits, dashes), `key="..."` (unique within the group), `label="..."` (chip text).
4. **Non-empty:** Every branch MUST contain at least one `###` H3 sub-step.
5. **No nesting:** Never nest a `[BRANCH_BEGIN]` inside another `[BRANCH_BEGIN]`.
6. **Stable numbering:** `branchPointId` is `<parentStepNumber>-<groupKey>`. Avoid renumbering earlier steps once published so deep links (`?branch=deployment:hana`) and saved localStorage choices stay intact.

---

## 5. Step Skip-Runs (`skipIf`)

Allow learners to skip a setup step they have already satisfied, using an HTML comment immediately below the `###` step heading:

```markdown
### 2. Set up your trial account
<!--
skipIf: "completed:hcp-create-trial-account"
skipLabel: "Skip — I already have a trial account"
skipReason: "You already completed Set Up a Free Tier Account"
-->

Follow these steps to create your account...
```

### Condition Grammar (used in both `condition=` and `skipIf:`)

| Expression | Example |
|---|---|
| `completed:<tutorial-slug>` | `completed:node-getting-started` |
| `completedMission:<mission-slug>` | `completedMission:btp-cap-onboarding` |
| `profile.<field> == '<value>'` | `profile.deployment == 'cloud'` (`field` ∈ `deployment \| role \| cloud`) |
| `profile.<field> in ['a','b']` | `profile.role in ['developer','architect']` |
| Combinators | `&&`, `and`, `!`, `(...)` |
