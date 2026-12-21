---
name: sap-tutorial-freshness-upgrade
description: Audit and upgrade existing SAP tutorials for technical freshness, deprecated CLI flags (cf v8, @sap/cds 7–10, npm), CAP 10 breaking changes, testedWith version declarations, signed provenance confidence, and the 27 approved SAP product/service name changes (Tranches 1 & 2, "on SAP platform" / "SAP Business AI Platform"). Use when reviewing, refreshing, or modernizing an existing tutorial.
---

# SAP Tutorial Freshness & Naming Upgrade Audit

Use this skill when asked to audit, refresh, or update an existing SAP tutorial
for outdated CLI commands, framework upgrades (such as CAP 10 / Node 22),
missing `testedWith` metadata, or the approved SAP product and service name
changes (Tranches 1 and 2).

## 1. Check Live Provenance & Freshness Confidence (Optional)

If the tutorial is already published on `developers.sap.com`, you can inspect its
current Markdown and provenance envelope:

```bash
# Fetch live published Markdown:
curl -fsSL "https://developers.sap.com/tutorials/<slug>.md"

# Check provenance & freshness confidence (high | medium | low | unknown):
curl -fsSL "https://developers.sap.com/content/tutorials/<slug>/provenance"
```

---

## 2. CLI Deprecation Audit (Shell & Console Fences)

Scan all `bash`, `sh`, `shell`, `console`, `terminal`, `powershell`, and `cmd`
code blocks for deprecated commands enforced by `scripts/lint-rules/data/cli-deprecations.json`:

| Tool | Deprecated pattern | Removed / Deprecated in | Required replacement |
|---|---|---|---|
| `cf` | `cf push ... --hostname <h>` | cf CLI v8 | Remove flag; add `routes:\n  - route: <hostname>.<domain>` in `manifest.yml` |
| `cf` | `cf push ... --no-hostname` | cf CLI v8 | Remove flag; set `no-route: true` in `manifest.yml` |
| `cf` | `cf push ... --no-route` | cf CLI v8 | Remove flag; set `no-route: true` in `manifest.yml` |
| `cf` | `cf map-route <app> <domain> --hostname <h>` | cf CLI v8 | Pass full route positionally: `cf map-route <app> <hostname>.<domain>` |
| `cf` | `cf create-route <space> <domain> --hostname <h>` | cf CLI v8 | Pass full hostname: `cf create-route <space> <hostname>.<domain>` |
| `cds` | `cds serve --in-memory` | `@sap/cds` 7 | `cds watch` |
| `cds` | `cds run` (for local dev loop) | `@sap/cds` 6 | `cds watch` |
| `npm` | `npm install --save <pkg>` | npm 5 | `npm install <pkg>` |
| `npm` | `npm install -g @sap/cds` | `@sap/cds-dk` 7 | `npm install -g @sap/cds-dk` (`@sap/cds` is the runtime library; `@sap/cds-dk` provides the `cds` CLI) |

---

## 3. CAP 10 & Modern Runtime Checks

When refreshing a CAP or Node.js tutorial, verify:

1. **Node.js version:** Minimum is **Node.js 22 LTS** (or 24 LTS). Native `node:sqlite` replaces `better-sqlite3` as the default SQLite driver.
2. **Removed CAP 10 flags:** Remove any instructions setting `service_level_restrictions`, `consistent_params`, `compat_save_drafts`, `compat_assert_not_null`, or `calc_elements` (these are unconditional in CAP 10 and ignored if set).
3. **Flipped CAP 10 defaults:** `ieee754compatible` is now `true`; `compat_srv_getters`, `compat_texts_entities`, and `legacyLocking` are now `false`.
4. **Error codes:** `@assert.notNull` now emits `ASSERT_NOT_NULL` instead of `ASSERT_MANDATORY`.
5. **CAP 10 Java protocols:** Application Services serve only `odata-v2`, `odata-v4`, and `odata-x4` by default — add `@rest` / `@hcql` or `cds.protocols.defaults` if a tutorial relies on non-OData protocols.
6. **Declare `testedWith` in frontmatter:**
   ```yaml
   testedWith:
     "@sap/cds": "10.x"
     node: "22"
   ```

---

## 4. Product & Service Name Changes (SAP Naming Center + Tranches 1 & 2)

For live bidirectional old↔new terminology verification, query the **SAP Naming Center** via the anonymous `lookup_sap_term` tool on `https://developers.sap.com/mcp/search`, `GET https://developers.sap.com/build/glossary`, or SAGE's built-in Naming Center audit (`auditMarkdownNaming`).

All 27 entries from **Tranche 1** and **Tranche 2** are approved and live.
- **Core rule:** Use the **approved full name at first mention** in body text, and permitted short forms afterward.
- Keep `"on SAP platform"` with lowercase `"platform"` (do not substitute `"SAP Business AI Platform"` inside individual service names that specify `"on SAP platform"`).
- **Preserve working technical identifiers:** Do **not** rename URLs, tutorial slugs/filenames, GitHub repo names, npm/Maven packages, CLI commands, API fields, or literal UI labels that have not yet changed on screen (if the UI still shows an old label, keep the literal `:ui[...]` label the learner must click and note the new name in surrounding prose).

### Tranche 1 (16 Entries)

| Previous name | Approved name to use (first mention) | Subsequent short forms / notes |
|---|---|---|
| OAuth 2.0 on SAP BTP | **OAuth 2.0 service on SAP platform** | "OAuth 2.0 service" or "service" (UI tile: "OAuth 2.0"). No "SAP" prefix or "OA 2.0". |
| Object Store on SAP BTP | **Object Store service on SAP platform** | "Object Store service" or "service" (UI tile: "Object Store"). No "SAP" prefix or "OSS". |
| PostgreSQL on SAP BTP, hyperscaler option | **PostgreSQL on SAP platform, hyperscaler option** | "hyperscaler option" or "option". Omits "service" in full name; no "SAP" prefix. |
| Redis on SAP BTP | **Redis service on SAP platform** | "Redis service", "Redis", or "service" (UI tile: "Redis"). No "SAP" prefix or "RS". |
| Redis on SAP BTP, hyperscaler option | **Redis service on SAP platform, hyperscaler option** | "hyperscaler option" or "option". Includes "service"; no "SAP" prefix. |
| SAP Alert Notification service for SAP BTP | **SAP alert notification service on SAP platform** | "alert notification service" or "service" (lowercase). Never "SAP ANS". |
| SAP Application Logging service for SAP BTP | **SAP Application Logging service on SAP platform** | "application logging service" or "service". Never "SAP ALS". |
| SAP BTP, Cloud Foundry runtime | **Cloud Foundry runtime on SAP platform** | "Cloud Foundry runtime" (lowercase "runtime"). No "SAP" prefix, "CF runtime", or "CFR". |
| SAP BTP, Kyma runtime | **Kyma runtime on SAP platform** | "Kyma runtime" (UI tile: "Kyma Runtime"). Omit "service"; no "SAP" prefix or "KRS". |
| SAP Cloud Management service for SAP BTP | **SAP Cloud Management service on SAP platform** | "cloud management service" or "service" (UI tile: "Cloud Management Service"). Never "SAP CMS"/"SCMS". |
| SAP HANA service for SAP BTP | **SAP HANA service on SAP platform** | "service" after first mention. *(Applies only to SAP HANA service; does NOT rename SAP HANA or SAP HANA Cloud.)* |
| SAP HTML5 Application Repository service for SAP BTP | **SAP HTML5 Application Repository service on SAP platform** | "service" in context. Never "SAP HTML5 ARS". |
| SAP Monitoring service for SAP BTP | **SAP Monitoring service on SAP platform** | "monitoring service" or "service". Never "SAP MS" or "SMS". |
| SAP Solution Lifecycle Management service for SAP BTP | **SAP Solution Lifecycle Management service on SAP platform** | "solution lifecycle management service" or "service". Never "SAP SLMS". |
| SAP Usage Data Management service for SAP BTP | **SAP Usage Data Management service on SAP platform** | "usage data management service" or "service". Never "SAP UDMS". |
| Dynatrace Agent Activation for SAP BTP | **Dynatrace Agent Activation service on SAP platform** | "Dynatrace Agent Activation service" or "service" (UI tile: "Dynatrace Agent Activation"). |

### Tranche 2 (11 Entries)

| Previous name | Approved name to use (first mention) | Subsequent short forms / notes |
|---|---|---|
| SAP BTP Administrator's Guide | **SAP Business AI Platform Administration Guide** | "administration guide" or "guide". Never "SAP BAIP Admin Guide". |
| SAP BTP Developer's Guide | **SAP Business AI Platform Developer's Guide** | "developer's guide" or "guide" (keep apostrophe). |
| SAP BTP, Cloud Foundry environment | **Cloud Foundry environment on SAP platform** | "Cloud Foundry environment" or "environment". No "SAP" prefix or "CFE". |
| SAP BTP, Kyma runtime, private cloud edition | **Kyma runtime on SAP platform, private cloud edition** | "Kyma runtime" (or retain edition when distinguishing variants). Never "PCE". |
| SAP BTP, partner-managed edition | **SAP platform, partner-managed edition** | In prose: "partner-managed edition of SAP platform", then "partner-managed edition". |
| MCP server for SAP BTP administration | **MCP server for SAP platform** | "MCP server" or "server". Spell out **Model Context Protocol** early. |
| PostgreSQL on SAP BTP | First mention: **PostgreSQL service on SAP platform** (base name: **PostgreSQL on SAP platform**) | "PostgreSQL service", "PostgreSQL", or "service" (UI tile: "PostgreSQL"). Never "PSQL". |
| PostgreSQL on SAP BTP for partners | First mention: **PostgreSQL service on SAP platform, partner-managed edition** | "PostgreSQL service", "PostgreSQL", or "service" (UI tile: "PostgreSQL for Partners"). |
| SAP Alert Notification service for SAP BTP, partner-managed edition | **SAP alert notification service on SAP platform, partner-managed edition** | "alert notification service" or "service" (lowercase common words). |
| business notifications option for SAP Alert Notification service for SAP BTP | **business notifications option for SAP alert notification service on SAP platform** | "business notifications option" or "option" (lowercase). Never "BNO". |
| multi-cloud foundation for SAP BTP | **multi-cloud foundation for SAP platform** | "multi-cloud foundation" or "foundation" (lowercase). |

---

## 5. Output Report Format

When auditing a tutorial, produce a structured report before making or committing edits:

1. **Provenance & Version Status:** Current `testedWith` entries (or recommended additions) and CAP/Node compatibility findings.
2. **Deprecated CLI Findings:** Line numbers, old commands, and exact replacements.
3. **Product & Service Naming Findings:** Line numbers, old name found, and approved Tranche 1/2 replacement (noting whether it is a first mention, subsequent mention, or literal UI label to preserve).
4. **Directive Modernization Opportunities:** Places where bare `**Button**`, `Ctrl+S`, or plain code fences can be upgraded using `sap-tutorial-author` conventions.
