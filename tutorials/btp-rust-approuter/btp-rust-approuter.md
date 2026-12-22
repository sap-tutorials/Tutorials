---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-btp--cloud-foundry-runtime-and-environment
tags:
  - tutorial>beginner
  - technology-platform>sap-btp--cloud-foundry-runtime-and-environment
  - node-js
  - open-source
time: 30
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
---

# Wrap an SAP Application Router with a Rust Accelerator
<!-- description -->Serve anonymous static assets through approuter-rs, optimize an allowlisted public image, and verify the immediate Node.js fallback before adopting the wrapper.

## You will learn
- How the Rust front door supervises an unmodified SAP Application Router
- How to configure anonymous static routes and a bounded image cache
- How to use the source-build binary override and bypass switch

## Prerequisites
- Rust 1.88 or later, Node.js 22 or later, npm, Git, and curl installed
- A Bash terminal on Linux or macOS, or WSL on Windows; Node.js and Rust must both be installed in that environment
- Internet access to install the SAP Application Router and fetch a public image
- No SAP BTP account or service binding is required for the local exercise

---

### Build the wrapper and create an Application Router {time=8m}

In an empty working directory, clone the SDK and build the binary. Skip cloning if you already have the checkout:

```bash
git clone https://github.com/sap-tutorials/sap-btp-rs.git
cd sap-btp-rs
cargo build --release -p sap-approuter-rs
cd ..
mkdir approuter-demo
cd approuter-demo
npm init -y
npm install @sap/approuter
mkdir static
```

Create `server.js`:

```js
'use strict';
require('@sap/approuter')().start();
```

Create `static/health.json`:

```json
{"status":"ok","demo":"anonymous-static"}
```

Create `xs-app.json`:

```json
{
  "authenticationMethod": "route",
  "routes": [
    {
      "source": "^/health\\.json$",
      "target": "health.json",
      "localDir": "static",
      "authenticationType": "none"
    }
  ]
}
```

This explicitly anonymous health file contains no business data. Do not make protected routes anonymous to obtain acceleration.

> [!NOTE]
> The Cargo package is `sap-approuter-rs`, but its compiled executable is `target/release/approuter-rs`. The npm launcher is named `sap-approuter-rs`. These names are not interchangeable.

### Configure a bounded public image proxy {time=4m}

Create `approuter-rs.toml` in `approuter-demo`:

```toml
[img_cdn]
enabled = true
allowed_hosts = ["raw.githubusercontent.com"]
max_width = 800
cache_max_bytes = 16777216
heal_enabled = false
```

The image handler is mounted at `/img-cdn`. Its host allowlist and DNS checks protect against server-side request forgery; private/loopback addresses are rejected. The `w` parameter is an output-width request and is clamped to `max_width`. The 16 MiB setting bounds cached processed bytes, not total process memory.

This example has no media store or private images. Do not extend it to authenticated media by widening the host allowlist. Private media needs the appropriate authorization integration before any shared cache lookup; a missing authorization destination must not be treated as authorization success.

### Start the Rust front door with a Node.js child {time=5m}

Run from `approuter-demo`:

```bash
SAP_APPROUTER_RS_BIN="$PWD/../sap-btp-rs/target/release/approuter-rs" \
  node ../sap-btp-rs/npm/approuter-rs/bin/sap-approuter-rs.cjs -- node server.js
```

The source launcher uses the explicit binary override, so no published npm platform package is needed. Keep this terminal open.

In a second terminal:

```bash
curl -i http://localhost:8080/health.json
```

> [!RESULT]
> You receive `200` with the static JSON body. The wrapper logs that its supervised child is ready and that it is listening on the external port. Node.js runs on a separate internal loopback port.

The Rust router can serve supported anonymous static and destination routes directly. It delegates protected XSUAA/IAS routes, login/logout paths, and CSRF-protected mutations to the SAP Application Router. Keep your application's existing security configuration and custom middleware; use `delegate_prefixes` for endpoints that must be handled by Node.js. This exercise demonstrates a small supported subset, not full compatibility with every Application Router extension.

### Fetch an image and inspect cache behavior {time=5m}

Use a public PNG from the UI5 sample repository:

```bash
curl -sS -D image-headers.txt -o image.webp --get \
  -H 'Accept: image/webp' \
  --data-urlencode 'u=https://raw.githubusercontent.com/UI5/openui5/master/src/sap.m/test/sap/m/images/SAPUI5.png' \
  --data-urlencode 'w=320' http://localhost:8080/img-cdn
cat image-headers.txt
```

Check the status before opening the file. On success, expect `Content-Type: image/webp`, `Vary: Accept`, and `X-Img-Cdn` ending in `src=origin`. Repeat the identical request; after the first successful fetch, the header should report `src=cache`. The image may be narrower than 320 pixels if the original is smaller.

Test rejection without changing your allowlist:

```bash
curl -i --get --data-urlencode 'u=https://example.com/image.png' http://localhost:8080/img-cdn
curl -i http://localhost:8080/img-cdn
```

An unapproved host returns `403`; a missing `u` parameter returns `400`.

> [!TROUBLESHOOT] The public image request fails
> Confirm the source image still exists and your network permits access. A non-200 response is not an image. Use another public PNG or JPEG on the same allowed host if the sample moves; never disable SSRF checks or allow private addresses to make this test pass.

### Exercise the Node.js bypass {time=5m}

Stop the Rust process with :kbd[Ctrl+C]. From `approuter-demo`, start the same launcher in bypass mode:

```bash
APPROUTER_RS_BYPASS=true \
  node ../sap-btp-rs/npm/approuter-rs/bin/sap-approuter-rs.cjs -- node server.js
```

Request `/health.json` again: the unmodified Node.js Application Router returns the same body on port `8080`. The Rust `/img-cdn` handler is not present in this minimal Node.js application. If your production application requires an equivalent image endpoint in bypass mode, keep or implement it in the Node.js application before rollout.

For a published release, install `@sap-tutorials/approuter-rs` in the Application Router module, retain `@sap/approuter`, and set its start script to `sap-approuter-rs -- node server.js`. Verify the wrapper and matching platform package exist for your OS/CPU first. Do not omit optional dependencies when relying on those binaries; the source override above is a separate local-development path.

For an existing development Cloud Foundry app using the npm launcher, the operator fallback is:

```bash
cf set-env <YOUR_APPROUTER_APP> APPROUTER_RS_BYPASS true
cf restart <YOUR_APPROUTER_APP>
```

Use the lowercase string `true`: the npm launcher's bypass check is exact. Restarting is required, but rebuilding and redeploying are not. To re-enable the Rust path, use `cf unset-env <YOUR_APPROUTER_APP> APPROUTER_RS_BYPASS` and restart again.

### Verify your understanding {time=3m}

Stop the demo process. Run the focused wrapper tests from the SDK checkout:

```bash
cd ../sap-btp-rs
cargo test -p sap-approuter-rs
```

Review the [hybrid Application Router MTA template](https://github.com/sap-tutorials/sap-btp-rs/blob/main/mta-templates/hybrid-approuter-cf/mta.yaml) before adapting the wrapper to a development deployment. Keep the existing Node.js child and security configuration and test both accelerated and bypass paths before routing real traffic.
