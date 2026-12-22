---
parser: v2
auto_validation: true
primary_tag: sap-cloud-application-programming-model
tags:
  - tutorial>beginner
  - sap-cloud-application-programming-model
  - technology-platform>sap-btp--cloud-foundry-runtime-and-environment
  - node-js
  - open-source
time: 30
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
---

# Add a Rust Rate-Limiting Edge to a CAP Node.js Application
<!-- description -->Put cap-edge-rs in front of a local SAP Cloud Application Programming Model application, verify pre-Node.js rate limiting, and exercise the original CAP runtime through the bypass switch.

## You will learn
- How the Rust proxy supervises a CAP Node.js child on a separate port
- How to configure and verify per-IP rate limits without HANA or Redis
- Why HANA BLOB acceleration is an explicit, security-sensitive opt-in

## Prerequisites
- Rust 1.88 or later, Node.js 22 or later, npm, Git, and curl installed
- The CAP development kit installed with `npm install -g @sap/cds-dk`
- A Bash terminal on Linux or macOS, or WSL on Windows; Node.js and Rust must both be installed in that environment
- Basic familiarity with CAP Node.js; no SAP BTP account or database is needed for this local exercise

---

### Build the edge and create a CAP application {time=8m}

In an empty working directory, clone the SDK and build the edge. Skip cloning if you already have the checkout:

```bash
git clone https://github.com/sap-tutorials/sap-btp-rs.git
cd sap-btp-rs
cargo build --release -p sap-cap-edge-rs
cd ..
cds init cap-edge-demo --nodejs
cd cap-edge-demo
cds add tiny-sample
npm install
```

The Cargo package name is `sap-cap-edge-rs`, its executable is `target/release/cap-edge-rs`, and the npm launcher is `sap-cap-edge-rs`.

Create `server.js` at the root of `cap-edge-demo`:

```js
import cds from '@sap/cds';

cds.on('bootstrap', (app) => {
  app.get('/health/ready', (_req, res) => {
    res.status(200).json({ status: 'ready', runtime: 'cap-nodejs' });
  });
  app.get('/edge-demo', (_req, res) => {
    res.status(200).json({ servedBy: 'cap-nodejs' });
  });
});

export default cds.server;
```

The current CAP generator creates an ES-module project (`"type": "module"`), so this server uses `import` and `export default`. These endpoints return harmless demo metadata and are intentionally public. They do not query a database. In an existing project, match its module format, extend your server instead of overwriting it, and retain all service `@requires` and `@restrict` annotations.

### Configure a local rate limit {time=4m}

Create `cap-edge.toml` at the application root:

```toml
[[rate_limits]]
path_prefix = "/edge-demo"
requests_per_minute = 2
burst = 2
```

This rule applies before requests reach CAP. With no Redis binding, the local limiter tracks each client IP for each rule. It allows a burst of two, then replenishes at two requests per minute. Requests outside this prefix are unaffected.

No `blob_routes`, media-access fast path, or coherence poller is enabled. The application therefore does not need HANA credentials.

### Start CAP behind the Rust edge {time=5m}

From `cap-edge-demo`:

```bash
SAP_CAP_EDGE_RS_BIN="$PWD/../sap-btp-rs/target/release/cap-edge-rs" \
  node ../sap-btp-rs/npm/cap-edge-rs/bin/sap-cap-edge-rs.cjs \
  --config cap-edge.toml --readiness-path /health/ready \
  -- ./node_modules/.bin/cds-serve
```

The source launcher uses a locally built binary, not an npm platform package. Keep this terminal open. Expect CAP on internal loopback port `4004` and the Rust edge on port `8080` by default. `PORT` controls the external port; `CAP_INTERNAL_PORT` controls the child port.

In a second terminal:

```bash
curl -i http://localhost:8080/health/ready
```

> [!RESULT]
> The response is `200` with `runtime: "cap-nodejs"`, demonstrating that the Rust edge forwarded the request to the child. The wrapper waits for child readiness before accepting external traffic.

For ordinary development without the edge, use `cds watch`. Here, `cds-serve` is deliberately the supervised child, as it would be in a deployed Node.js module.

### Verify rejection before the CAP handler {time=5m}

Run these requests together, before the quota replenishes:

```bash
for attempt in 1 2 3; do
  curl -sS -i http://localhost:8080/edge-demo
done
```

> [!RESULT]
> From a fresh edge process, the first two requests return `200` and `servedBy: "cap-nodejs"`. The third returns `429` with `Retry-After`; it is rejected before reaching the CAP endpoint. `/health/ready` remains accessible.

If earlier requests consumed the quota, restart the demo edge and try again. This is a local single-instance check, not a load test or a performance benchmark.

Multiple Cloud Foundry instances each have their own local limiter unless a distributed backend is configured. The binary can discover a Redis binding and falls back to local limiting on Redis failures. Review trusted-proxy/client-IP behavior before deployment; never regard an arbitrary caller-supplied forwarding header as a trustworthy identity.

### Verify bypass and understand fast-path boundaries {time=5m}

Stop the edge with :kbd[Ctrl+C]. Run the original CAP child directly through the launcher's bypass:

```bash
PORT=8080 CAP_EDGE_RS_BYPASS=true \
  node ../sap-btp-rs/npm/cap-edge-rs/bin/sap-cap-edge-rs.cjs \
  -- ./node_modules/.bin/cds-serve
```

Repeat the three requests. All three now return `200`: the Rust rate limiter is no longer running. The CAP application still owns its business logic and service authorization.

For a published release, retain your CAP dependencies, install `@sap-tutorials/cap-edge-rs`, and use a start script such as `sap-cap-edge-rs -- ./node_modules/.bin/cds-serve` on Linux. Verify the wrapper and matching platform package are published for your OS/CPU first, and keep optional dependencies when relying on prebuilt binaries.

For an existing development Cloud Foundry application using that npm launcher:

```bash
cf set-env <YOUR_CAP_APP> CAP_EDGE_RS_BYPASS true
cf restart <YOUR_CAP_APP>
```

To restore the edge, unset `CAP_EDGE_RS_BYPASS` and restart. Use the exact lowercase value `true` with the npm launcher.

> [!CAUTION]
> The edge does not automatically enforce CAP service annotations on native fast paths. HANA BLOB routes can bypass CAP handlers and return cached compressed content directly. Never map an OData/business-data endpoint into a BLOB route just to make it faster. Enable fast paths only for intentionally public content with reviewed visibility/status rules, table/column mappings, and cache invalidation. Keep authenticated or tenant-specific data delegated to CAP unless equivalent authorization is explicitly implemented and verified.

The [configuration source](https://github.com/sap-tutorials/sap-btp-rs/blob/main/crates/sap-cap-edge/src/config.rs) describes BLOB routes, cache TTL, concurrency shedding (`503`), and coherence settings. They are separate capabilities, not features demonstrated by this proxy-only exercise. The [hybrid CAP MTA template](https://github.com/sap-tutorials/sap-btp-rs/blob/main/mta-templates/hybrid-cap-cf/mta.yaml) is a starting point for an adapted development deployment, not a production-security checklist.

### Verify your understanding {time=3m}

Stop the CAP child. Run the focused binary tests from the SDK checkout:

```bash
cd ../sap-btp-rs
cargo test -p sap-cap-edge-rs
```

Continue with :tutorial[btp-rust-guardrails] to validate memory text and proposed read-only queries without executing them.
