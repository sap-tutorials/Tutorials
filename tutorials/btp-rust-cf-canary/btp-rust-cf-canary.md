---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-btp--cloud-foundry-runtime-and-environment
tags:
  - tutorial>beginner
  - technology-platform>sap-btp--cloud-foundry-runtime-and-environment
  - technology-platform>sap-business-technology-platform
  - open-source
time: 35
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
placeholders: auto
---

# Deploy a Rust Service-Binding Canary on SAP BTP
<!-- description -->Run the btp-cf-canary example locally, deploy a standalone static binary to Cloud Foundry, and distinguish application readiness from live service connectivity.

## You will learn
- How to inspect health and credential-free diagnostics
- How to deploy a Rust binary without a Node.js runtime
- How optional HANA, Credential Store, and JWT probes behave

## Prerequisites
- Rust 1.88 or later, Git, and curl installed
- A Bash terminal on Linux or macOS, or WSL on Windows; run all commands in the same environment
- An SAP BTP development subaccount with Cloud Foundry enabled and a space you can deploy to
- Cloud Foundry CLI v8 authenticated to that space, with SSH access enabled for applications
- Zig and cargo-zigbuild installed for the static cross-build
- Recommended: :tutorial[btp-rust-service-bindings]

---

### Run the canary locally {time=5m}

Clone the repository if you have not already done so. Run from its root:

```bash
git clone https://github.com/sap-tutorials/sap-btp-rs.git
cd sap-btp-rs
cargo run -p btp-cf-canary
```

Keep the process running. In another terminal:

```bash
curl -fsS http://localhost:8080/health/live
curl -fsS http://localhost:8080/health/ready
curl -fsS http://localhost:8080/diagnostics
```

> [!RESULT]
> With no bindings, liveness reports `status: "ok"`, readiness reports `status: "ready"` with `bound_services: 0`, and diagnostics lists empty `services` and unbound `typed_bindings`. Readiness does not prove that a database or another service is reachable.

`PORT` overrides `8080`. Local `default-env.json` is read from the working directory. Start without real credentials for this first check.

### Check the optional probes {time=5m}

Use `-i` to retain error responses:

```bash
curl -i http://localhost:8080/probes/hana
curl -i http://localhost:8080/probes/credstore/demo-password
curl -i http://localhost:8080/probes/xssec
curl -i -H 'x-correlationid: canary-tutorial' http://localhost:8080/diagnostics
```

| Request without bindings | Expected status | Meaning |
| --- | --- | --- |
| `/probes/hana` | `503` | HANA pool is unavailable |
| `/probes/credstore/demo-password` | `503` | Credential Store client is unavailable |
| `/probes/xssec` | `503` | Neither XSUAA nor IAS validator is available |
| `/diagnostics` | `200` | Metadata can still be inspected |

The diagnostics response echoes the correlation ID. It deliberately omits raw service credentials; it still contains infrastructure metadata such as instance names and application information.

Run the endpoint tests, then stop the local server with :kbd[Ctrl+C]:

```bash
cargo test -p btp-cf-canary
```

### Build a standalone static binary {time=10m}

From the repository root:

```bash
rustup target add x86_64-unknown-linux-musl
cargo install cargo-zigbuild --locked
cargo zigbuild --release --target x86_64-unknown-linux-musl -p btp-cf-canary
mkdir -p canary-deploy
cp target/x86_64-unknown-linux-musl/release/btp-cf-canary canary-deploy/btp-cf-canary
chmod +x canary-deploy/btp-cf-canary
```

Zig must be on your `PATH`. Use a Linux x86-64 Cloud Foundry target for this artifact; a macOS or Windows host executable is not a deployable substitute. On Linux with the musl toolchain installed, `cargo build --release --target x86_64-unknown-linux-musl -p btp-cf-canary` is an alternative.

> [!IMPORTANT]
> The repository's `examples/btp-cf-canary/mta.yaml` is a **three-module hybrid pilot**, not a standalone deployment: it also builds CAP and AppRouter applications and references existing `tutorials-*` service instances. This exercise intentionally uses a separate manifest and does not adopt those instances.

### Deploy without a public route {time=7m}

Create `canary-deploy/manifest.yml`:

```yaml
applications:
  - name: btp-rust-tutorial-canary
    path: .
    buildpacks:
      - binary_buildpack
    memory: 64M
    disk_quota: 128M
    instances: 1
    no-route: true
    command: chmod +x ./btp-cf-canary && exec ./btp-cf-canary
    health-check-type: http
    health-check-http-endpoint: /health/ready
    env:
      LOG_FORMAT: json
      RUST_LOG: btp_cf_canary=info,sap_btp_env=info
```

Check your target, available buildpack, and quota before deploying:

```bash
cf target
cf buildpacks
cf space <YOUR_DEV_SPACE>
cf push -f canary-deploy/manifest.yml
cf app btp-rust-tutorial-canary
cf logs btp-rust-tutorial-canary --recent
```

Replace `<YOUR_DEV_SPACE>` with your existing development space. Do not continue if the target is production or if a different application already uses this name. Confirm the app is running, has no route, and its logs show the listen port (normally `8080`).

> [!CAUTION]
> The canary's diagnostics and service probes are not protected by an application-wide authorization layer. Keep it unrouted in a development space, especially when binding real services. Use a separate subaccount for production; do not deploy this diagnostic exercise there.

### Inspect the deployed application through SSH {time=5m}

In a separate terminal, open a tunnel. If logs show a port other than `8080`, replace the last port with that value:

```bash
cf ssh btp-rust-tutorial-canary -L 18080:127.0.0.1:8080
```

Leave that SSH session open. From your local terminal:

```bash
curl -fsS http://localhost:18080/health/ready
curl -fsS http://localhost:18080/diagnostics
```

Expect `runtime: "cloud-foundry"` and application metadata. With no bindings, the service count remains zero.

If you have an existing, approved **development** HANA/HDI service instance, you can optionally bind it without creating a new service:

```bash
cf services
cf bind-service btp-rust-tutorial-canary <YOUR_DEV_HANA_INSTANCE>
cf restart btp-rust-tutorial-canary
```

Reconnect the SSH tunnel after the restart. Request `/diagnostics` and `/probes/hana` through port `18080`. A successful HANA ping returns `200` and `ok: true`; a configured binding alone is not proof of connectivity. Do not weaken certificate validation to make the probe pass.

Credential Store requires a real binding, an approved password alias, and `CREDSTORE_NAMESPACE` configured for that namespace. Its endpoint is `/probes/credstore/{alias}` and reports only existence, never the password. The JWT endpoint requires XSUAA or IAS; a bound validator with no bearer header returns `401`. Do not paste tokens or service keys into source, logs, screenshots, or issue comments.

> [!TROUBLESHOOT] SSH is unavailable
> Ask your development-space administrator to confirm SSH policy and application SSH access. Do not work around this by exposing bound-service probes publicly.

### Clean up and verify your understanding {time=3m}

Close the SSH session. Delete only the application created in this exercise:

```bash
cf delete btp-rust-tutorial-canary
```

This does not delete existing service instances. If you later package your own Rust service as an MTA, use the [standalone Rust template](https://github.com/sap-tutorials/sap-btp-rs/tree/main/mta-templates/standalone-rust-cf) and adapt its module names, build paths, and service requirements to your development environment.
