---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-business-technology-platform
tags:
  - tutorial>beginner
  - technology-platform>sap-business-technology-platform
  - technology-platform>sap-btp--kyma-runtime
  - open-source
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
---

# Resolve SAP BTP Service Bindings in Rust
<!-- description -->Use the sap-btp-env crate to discover service bindings, select an instance explicitly, and handle secrets without exposing them in diagnostics.

## You will learn
- How to use a workspace crate without depending on a crates.io release
- How Cloud Foundry, Kyma, and local binding discovery differ
- How to handle missing or ambiguous bindings and redact secret values

## Prerequisites
- Rust 1.88 or later and Git installed
- Basic familiarity with Rust and Cargo
- A Bash terminal on Linux or macOS, or WSL on Windows; run all commands in the same environment
- No SAP BTP account or real service credentials are required for this local exercise

---

### Create a local SDK consumer {time=5m}

In an empty working directory, clone the SDK and create a **sibling** application:

```bash
git clone https://github.com/sap-tutorials/sap-btp-rs.git
cargo new btp-bindings-demo --edition 2024
cd btp-bindings-demo
```

Add this dependency to the existing `[dependencies]` section in `Cargo.toml`:

```toml
sap-btp-env = { path = "../sap-btp-rs/crates/sap-btp-env" }
```

> [!NOTE]
> These tutorials use the repository sources. They do not require published Rust crates or npm platform packages. Keep the two directories side by side so the relative dependency path resolves.

### Discover bindings without printing credentials {time=7m}

Replace `src/main.rs` with:

```rust
use sap_btp_env::{BtpEnvironment, SecretString, ServiceQuery, ensure_rustls_ring_provider};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    ensure_rustls_ring_provider();
    let env = BtpEnvironment::load()?;
    println!("port={}, cloud_foundry={}", env.port(), env.is_cloud_foundry());

    let query = ServiceQuery::by_label("hana");
    let services = env.find_services(&query);
    println!("hana_bindings={}", services.len());
    for service in services {
        println!("instance={}, label={}", service.name, service.label);
    }

    match env.find_service(&ServiceQuery::by_name("demo-hana")) {
        Ok(service) => println!("selected={}", service.name),
        Err(error) => println!("selection failed: {error}"),
    }

    // Synthetic text, not a real credential.
    let secret = SecretString::new("synthetic-value");
    assert!(!format!("{secret:?}").contains("synthetic-value"));
    println!("secret_debug={secret:?}");
    Ok(())
}
```

Run the application:

```bash
cargo run
```

> [!RESULT]
> In a clean local environment, the port is `8080`, `cloud_foundry=false`, and `hana_bindings=0`. Instance selection reports a missing binding, and the synthetic secret prints as `SecretString([REDACTED])`.

Initialize the Rust TLS provider before constructing SDK HTTP clients. This example does not make a network request.

> [!CAUTION]
> Redaction applies to `SecretString`'s `Debug` output, not to all objects. `VcapService.credentials` is raw JSON and `SecretString` supports serialization. Never log the complete environment, serialize credentials into an HTTP response, or print `secret.expose()`.

### Supply a safe local binding fixture {time=5m}

Create `default-env.json` in `btp-bindings-demo`, the application's working directory:

```json
{
  "VCAP_SERVICES": {
    "hana": [
      {
        "name": "demo-hana",
        "label": "hana",
        "plan": "hdi-shared",
        "tags": ["hana"],
        "credentials": {}
      }
    ]
  }
}
```

Add local credential files to your application's `.gitignore`, even though this particular fixture is empty:

```text
default-env.json
default-env-admin.json
.env
```

Run `cargo run` again. Expect `hana_bindings=1` and `selected=demo-hana`. The empty credentials demonstrate discovery only; they cannot open a database connection. Real credentials must come from managed service bindings or a protected local environment, never from source code.

### Understand runtime precedence and explicit selection {time=5m}

`BtpEnvironment::load()` chooses its binding source in this order:

| Priority | Source | Use |
| --- | --- | --- |
| 1 | Nonempty `VCAP_SERVICES` environment variable | Cloud Foundry service bindings |
| 2 | Nonempty `SERVICE_BINDING_ROOT` environment variable | Mounted Kyma/Kubernetes binding directory |
| 3 | `./default-env.json` | Local fallback in the process working directory |

These sources are alternatives, not an automatic merge. Malformed JSON in a selected source returns an error rather than silently using the next source. `VCAP_APPLICATION`, `PORT`, and the `destinations` environment variable are handled separately. `load()` does **not** automatically read `default-env-admin.json`; use `from_env_file()` explicitly if needed.

To observe the environment override without changing your shell permanently:

```bash
VCAP_SERVICES='{}' cargo run
```

> [!RESULT]
> The nonempty JSON string `{}` takes precedence over the file: the binding count returns to zero.

For Kyma, each binding is a subdirectory beneath `SERVICE_BINDING_ROOT`. Files such as `type`, `plan`, and `tags` describe the binding; credential files become fields in its credentials object. See the [loader implementation](https://github.com/sap-tutorials/sap-btp-rs/blob/main/crates/sap-btp-env/src/loader.rs) for this crate's supported layout.

When multiple instances share a label or tag, `find_service()` returns an ambiguity error. Add a second fixture entry named `demo-hana-2` and run again: the count becomes two, but selection by `demo-hana` still succeeds. Use exact instance selection in applications that require a particular binding.

Typed helpers include `hana(Some("demo-hana"))`, `xsuaa()`, `ias()`, `credstore()`, and `destination_service()`. They deserialize credentials, so they require a real binding shape, unlike the empty fixture. `destination("srv-api")` looks up the MTA `destinations` array; it is not a Destination service API call.

### Verify your understanding {time=3m}

Run the crate's focused tests from the SDK checkout:

```bash
cd ../sap-btp-rs
cargo test -p sap-btp-env
```

These tests cover typed credential parsing, secret redaction, local files, and the Kyma binding directory layout without requiring live SAP BTP services.

Continue with :tutorial[btp-rust-cf-canary] to run an HTTP application that reports binding metadata without exposing credentials.
