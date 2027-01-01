---
parser: v2
auto_validation: true
primary_tag: technology-platform>sap-ai-core
tags:
  - tutorial>intermediate
  - technology-platform>sap-ai-core
  - technology-platform>sap-hana-cloud
  - business-development>sap-business-ai-platform
  - python
  - openai
time: 25
author_name: Thomas Jung
author_profile: https://github.com/jung-thomas
testedWith:
  Python: "3.12 (Pure-Rust WASM Sandbox)"
  "SAP AI Core": "ai_core_sdk / gen_ai_hub mock shims"
  "SAP HANA Cloud": "Vector Engine (REAL_VECTOR)"
---

# Build a Semantic RAG Pipeline with SAP HANA Cloud Vector Engine and SAP Generative AI Hub

<!-- description -->Build an end-to-end Retrieval-Augmented Generation (RAG) pipeline in Python using SAP AI Core, SAP Generative AI Hub, and SAP HANA Cloud Vector Engine directly in your browser.

## You will learn

- How to inspect foundation model deployments and scenarios on **SAP AI Core** with `ai_core_sdk`
- How to generate embeddings via `gen_ai_hub.proxy.native.openai` and rank documents in **SAP HANA Cloud Vector Engine** using `COSINE_SIMILARITY`
- How to ingest custom `REAL_VECTOR` knowledge documents and compare `COSINE_SIMILARITY` against `L2DISTANCE`
- How to assemble a grounded RAG prompt and audit token usage with `openai.chat.completions.create`
- How to express the same RAG chain using the LangChain proxy (`gen_ai_hub.proxy.langchain.openai`) and build a reusable multi-query Q&A helper

## Prerequisites

- Optional: complete :tutorial[platform-playground-python-hana]{label="Query SAP HANA Cloud with Python, hdbcli, and hana_ml in Your Browser"} first
- Any modern desktop or mobile web browser with WebAssembly enabled (no cloud account or local Python installation required)

---

### Inspect SAP AI Core deployments and scenarios with `ai_core_sdk` {time=3m}

Before generating embeddings or calling a chat model on **SAP Business AI Platform**, enterprise Python applications typically verify which **SAP AI Core** scenarios and foundation model deployments are active in their resource group. The official **`ai_core_sdk`** exposes **`AICoreV2Client`** for querying scenarios (`client.scenario.query()`), listing running deployments (`client.deployment.query(status="RUNNING")`), and inspecting individual inference endpoints (`client.deployment.get(...)`).

Click :ui[Run Python (F9)]{type=button} (or press :kbd[F9] inside the editor) to inspect the scenarios and running foundation model deployments available in the sandbox:

:::playground{runtime="python" title="Step 1: Inspect SAP AI Core Deployments"}

```python [main.py]
from ai_core_sdk.ai_core_v2_client import AICoreV2Client

client = AICoreV2Client(
    base_url="https://api.ai.sandbox.sap.internal/v2",
    resource_group="default",
)

scenarios = client.scenario.query()
print(f"SAP AI Core Scenarios ({scenarios.count}):")
for sc in scenarios.resources:
    print(f"  - {sc.id}: {sc.name}")

deployments = client.deployment.query(status="RUNNING")
print(f"\nRunning Deployments ({deployments.count}):")
for dep in deployments.resources:
    model = dep.details["resources"]["backend_details"]["model"]["name"]
    print(f"  - {dep.id} | model={model} | scenario={dep.scenario_id} | status={dep.status}")

emb_dep = client.deployment.get("d-emb3-sandbox-002")
print(f"\nEmbedding Endpoint: {emb_dep.deployment_url}")
```

:::

Notice how **`AICoreV2Client`** organizes governance metadata across your **SAP AI Core** tenant:

1. **Scenarios** group related AI workloads, such as `foundation-models` for **SAP Generative AI Hub** and `hana-rag-pipeline` for vector RAG orchestration.
2. **Deployments** expose live inference endpoints (`deployment_url`) and nested model metadata inside `dep.details["resources"]["backend_details"]["model"]["name"]`.
3. **Status filtering** (`status="RUNNING"`) ensures your application only routes traffic to active deployments.

> [!RESULT]
> The console lists **2** SAP AI Core scenarios (`foundation-models` and `hana-rag-pipeline`), **3** running deployments (`gpt-4o`, `text-embedding-3-small`, and `claude-3.5-sonnet`), and the inference URL `https://api.ai.sandbox.sap.internal/v2/inference/deployments/d-emb3-sandbox-002`.

> [!TIP]
> You can also inspect deployment configurations by calling `client.configuration.query()` and iterating over `.resources`.

---

### Generate embeddings with `gen_ai_hub.proxy.native.openai` and rank docs with `COSINE_SIMILARITY` {time=4m}

**SAP Generative AI Hub** provides a drop-in native OpenAI proxy (`from gen_ai_hub.proxy.native import openai`) that routes embedding and chat requests through **SAP AI Core** without hardcoding external vendor credentials.

In **SAP HANA Cloud Vector Engine**, dense embeddings are stored natively as **`REAL_VECTOR`** columns. The sandbox database comes pre-seeded with the **`SAP_DOCS_VECTORS`** table (`ID`, `TITLE`, `CONTENT`, `EMBEDDING`), containing 6 SAP documentation records embedded as deterministic 8-dimensional semantic vectors so similarity ranking works offline in WebAssembly. To score every row against a user query, serialize the Python float list with `json.dumps(query_vector)` and bind it into **`COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?))`**.

Click :ui[Run Python (F9)]{type=button} to embed a question about **SAP HANA Cloud Vector Engine** and retrieve the top 3 matching documents:

:::playground{runtime="python" title="Step 2: Embeddings & HANA Vector COSINE_SIMILARITY"}

```python [main.py]
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.native import openai

question = "How does SAP HANA Cloud Vector Engine store REAL_VECTOR embeddings and compute COSINE_SIMILARITY?"

emb_response = openai.embeddings.create(
    model_name="text-embedding-3-small",
    input=question,
)
query_vector = emb_response.data[0].embedding
print(f"Embedding model: {emb_response.model} | dimensions: {len(query_vector)} | tokens: {emb_response.usage.total_tokens}")
print(f"First 4 dims: {query_vector[:4]}")

with dbapi.connect(
    address="sandbox.hana.cloud.sap.internal",
    port=443,
    user="DBADMIN",
    password="pw",
) as conn:
    cur = conn.cursor()
    cur.execute(
        "SELECT ID, TITLE, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
        "FROM SAP_DOCS_VECTORS "
        "ORDER BY SCORE DESC "
        "LIMIT 3",
        (json.dumps(query_vector),),
    )
    rows = cur.fetchall()

print("\nTop-3 semantic matches (COSINE_SIMILARITY):")
for doc_id, title, score in rows:
    print(f"  #{doc_id} | score={score:.4f} | {title}")
```

:::

> [!RESULT]
> The embedding response reports `model: text-embedding-3-small`, `dimensions: 8`, `tokens: 13`, and **SAP HANA Cloud Vector Engine** ranks the top 3 matches by descending `COSINE_SIMILARITY`:
> - `#1 | score=0.9993 | SAP HANA Cloud Vector Engine`
> - `#3 | score=0.3576 | Generative AI Hub on SAP AI Core`
> - `#6 | score=0.3548 | Multi-Target Applications on Cloud Foundry`

:ask[Why does SAP HANA Cloud Vector Engine use TO_REAL_VECTOR() with parameterized SQL queries?]

---

### Compare `COSINE_SIMILARITY` vs `L2DISTANCE` and ingest custom knowledge vectors {time=4m}

**SAP HANA Cloud Vector Engine** supports multiple distance and similarity metrics in SQL:

| SQL Function | What It Measures | Best Match | `ORDER BY` Direction |
| --- | --- | --- | --- |
| `COSINE_SIMILARITY(v1, v2)` | Cosine of the angle between two vectors (`-1.0` to `1.0`) | Closest to `1.0` | `DESC` (higher is closer) |
| `L2DISTANCE(v1, v2)` | Euclidean straight-line distance (`0.0` to `∞`) | Closest to `0.0` | `ASC` (lower is closer) |

When embeddings are unit-normalized (length `1.0`), `COSINE_SIMILARITY` descending and `L2DISTANCE` ascending produce the exact same nearest-neighbor ranking.

You can ingest new domain knowledge into `SAP_DOCS_VECTORS` at any time by embedding the document text with `openai.embeddings.create(...)` and running `INSERT INTO SAP_DOCS_VECTORS (ID, TITLE, CONTENT, EMBEDDING) VALUES (?, ?, ?, TO_REAL_VECTOR(?))`.

Click :ui[Run Python (F9)]{type=button} to insert document `#7` (**SAP Fiori Elements UI5 Annotations**) and compare top-3 rankings across both vector metrics:

:::playground{runtime="python" title="Step 3: Ingest Custom Vectors & Compare L2DISTANCE"}

```python [main.py]
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.native import openai

new_doc_id = 7
new_title = "SAP Fiori Elements UI5 Annotations"
new_content = "Build responsive SAP Fiori Elements tables and Horizon UX frontends with CDS UI annotations."

doc_vec = openai.embeddings.create(
    model_name="text-embedding-3-small",
    input=f"{new_title} {new_content}",
).data[0].embedding

query = "How do I build an SAP Fiori Elements UI5 table frontend with annotations?"
query_vec = openai.embeddings.create(
    model_name="text-embedding-3-small",
    input=query,
).data[0].embedding

with dbapi.connect(address="sandbox.hana.cloud.sap.internal", port=443) as conn:
    cur = conn.cursor()
    cur.execute(
        "INSERT INTO SAP_DOCS_VECTORS (ID, TITLE, CONTENT, EMBEDDING) "
        "VALUES (?, ?, ?, TO_REAL_VECTOR(?))",
        (new_doc_id, new_title, new_content, json.dumps(doc_vec)),
    )
    conn.commit()
    print(f"Inserted document #{new_doc_id}: {new_title}")

    cur.execute(
        "SELECT ID, TITLE, "
        "COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS COS_SCORE, "
        "L2DISTANCE(EMBEDDING, TO_REAL_VECTOR(?)) AS L2_DIST "
        "FROM SAP_DOCS_VECTORS "
        "ORDER BY COS_SCORE DESC "
        "LIMIT 3",
        (json.dumps(query_vec), json.dumps(query_vec)),
    )
    by_cosine = cur.fetchall()

    cur.execute(
        "SELECT ID, TITLE, "
        "L2DISTANCE(EMBEDDING, TO_REAL_VECTOR(?)) AS L2_DIST, "
        "COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS COS_SCORE "
        "FROM SAP_DOCS_VECTORS "
        "ORDER BY L2_DIST ASC "
        "LIMIT 3",
        (json.dumps(query_vec), json.dumps(query_vec)),
    )
    by_l2 = cur.fetchall()

print("\nTop-3 by COSINE_SIMILARITY (higher is closer):")
for doc_id, title, cos_score, l2_dist in by_cosine:
    print(f"  #{doc_id} | cosine={cos_score:.4f} | l2={l2_dist:.4f} | {title}")

print("\nTop-3 by L2DISTANCE (lower is closer):")
for doc_id, title, l2_dist, cos_score in by_l2:
    print(f"  #{doc_id} | l2={l2_dist:.4f} | cosine={cos_score:.4f} | {title}")
```

:::

> [!RESULT]
> Both queries return the exact same top-3 ranking, with your newly ingested document `#7` at the top:
> - `#7 | cosine=0.9897 | l2=0.1436 | SAP Fiori Elements UI5 Annotations`
> - `#6 | cosine=0.0627 | l2=1.3692 | Multi-Target Applications on Cloud Foundry`
> - `#4 | cosine=0.0580 | l2=1.3726 | AppRouter and OAuth 2.0 Security`

> [!TIP]
> Try changing `query` to `"How do I configure Cloud Connector destinations and API integration?"` and press :kbd[F9] to observe how the cosine scores and L2 distances shift across all 7 rows.

---

### Assemble a grounded RAG answer with `chat.completions.create` {time=5m}

Now combine vector retrieval from **SAP HANA Cloud Vector Engine** with text synthesis on **SAP Generative AI Hub**. Instead of letting an LLM rely on static training weights, a **Retrieval-Augmented Generation (RAG)** pipeline injects the top-`k` authoritative passages directly into the prompt and audits token usage via `completion.usage`.

Click :ui[Run Python (F9)]{type=button} to execute the complete native OpenAI proxy RAG flow:

:::playground{runtime="python" title="Step 4: End-to-End Native OpenAI Proxy RAG"}

```python [main.py]
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.native import openai

question = "How do SAP HANA Cloud Vector Engine and SAP Generative AI Hub work together for RAG?"

query_vec = openai.embeddings.create(
    model_name="text-embedding-3-small",
    input=question,
).data[0].embedding

with dbapi.connect(address="sandbox.hana.cloud.sap.internal", port=443) as conn:
    cur = conn.cursor()
    cur.execute(
        "SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
        "FROM SAP_DOCS_VECTORS "
        "ORDER BY SCORE DESC "
        "LIMIT 2",
        (json.dumps(query_vec),),
    )
    hits = cur.fetchall()

context_block = "\n".join([
    f"- [{title}] (score={score:.3f}): {content}"
    for title, content, score in hits
])

completion = openai.chat.completions.create(
    model_name="gpt-4o",
    messages=[
        {
            "role": "system",
            "content": "You are an enterprise architect. Answer strictly using the retrieved context.",
        },
        {
            "role": "user",
            "content": f"Context:\n{context_block}\n\nQuestion: {question}",
        },
    ],
    temperature=0.0,
)

print("Retrieved Context:")
print(context_block)
print("\nGrounded Answer:")
print(completion.choices[0].message.content)
print(
    f"\nToken Usage -> prompt: {completion.usage.prompt_tokens}, "
    f"completion: {completion.usage.completion_tokens}, "
    f"total: {completion.usage.total_tokens}"
)
```

:::

> [!RESULT]
> The console prints the top 2 retrieved passages (`[Generative AI Hub on SAP AI Core]` with `score=0.966` and `[SAP HANA Cloud Vector Engine]` with `score=0.573`), the grounded response prefixed with `[SAP Generative AI Hub (gpt-4o)]`, and `Token Usage -> prompt: 72, completion: 99, total: 171`.

Review how the three stages of your RAG pipeline fit together:

:::walkthrough

```python
# Stage 1: Embed the user question via SAP Generative AI Hub
query_vec = openai.embeddings.create(
    model_name="text-embedding-3-small",
    input=question,
).data[0].embedding

# Stage 2: Retrieve top-2 grounded passages from SAP HANA Cloud Vector Engine
cur.execute(
    "SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
    "FROM SAP_DOCS_VECTORS ORDER BY SCORE DESC LIMIT 2",
    (json.dumps(query_vec),),
)
hits = cur.fetchall()

# Stage 3: Inject retrieved passages into a grounded chat completion
completion = openai.chat.completions.create(
    model_name="gpt-4o",
    messages=[
        {"role": "system", "content": "Answer strictly using the retrieved context."},
        {"role": "user", "content": f"Context:\n{context_block}\n\nQuestion: {question}"},
    ],
    temperature=0.0,
)
```

1. {1-5} **Embed the query:** Convert the user's question into a dense vector using `text-embedding-3-small` through the **SAP Generative AI Hub** native proxy.
2. {7-13} **Retrieve top-k context:** Push `COSINE_SIMILARITY` ranking down to **SAP HANA Cloud Vector Engine** using `TO_REAL_VECTOR(?)` so only the highest-scoring rows cross the network.
3. {15-23} **Generate a grounded response:** Pass the formatted passages inside the user prompt, enforce deterministic grounding with `temperature=0.0`, and invoke `gpt-4o` on **SAP AI Core**.

:::

:ask[How does setting temperature=0.0 improve reliability in enterprise RAG pipelines on SAP Generative AI Hub?]

---

### Build the same RAG chain with `gen_ai_hub.proxy.langchain.openai` {time=4m}

Many enterprise AI teams standardize on **LangChain** so they can compose retrievers, prompt templates, and tool-calling agents uniformly. **SAP Generative AI Hub** ships drop-in LangChain proxy classes under **`gen_ai_hub.proxy.langchain.openai`** that map directly onto your **SAP AI Core** deployments using the **`proxy_model_name`** parameter:

| Capability | Native OpenAI Proxy (`gen_ai_hub.proxy.native.openai`) | LangChain Proxy (`gen_ai_hub.proxy.langchain.openai`) |
| --- | --- | --- |
| Single query embedding | `openai.embeddings.create(model_name=..., input=q).data[0].embedding` | `OpenAIEmbeddings(proxy_model_name=...).embed_query(q)` |
| Batch document embeddings | `openai.embeddings.create(model_name=..., input=[...])` | `OpenAIEmbeddings(proxy_model_name=...).embed_documents([...])` |
| Chat generation | `openai.chat.completions.create(model_name=..., messages=...)` | `ChatOpenAI(proxy_model_name=...).invoke(prompt)` |
| Response text access | `completion.choices[0].message.content` | `ai_message.content` (and `ai_message.response_metadata["model_name"]`) |

Click :ui[Run Python (F9)]{type=button} to run the security-focused RAG query using `OpenAIEmbeddings` and `ChatOpenAI`:

:::playground{runtime="python" title="Step 5: LangChain Proxy (OpenAIEmbeddings + ChatOpenAI)"}

```python [main.py]
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.langchain.openai import ChatOpenAI, OpenAIEmbeddings

embeddings_client = OpenAIEmbeddings(proxy_model_name="text-embedding-3-small")
llm = ChatOpenAI(proxy_model_name="gpt-4o", temperature=0.0)

question = "How do AppRouter and OAuth 2.0 protect routes with JWT scopes on SAP Business AI Platform?"
query_vec = embeddings_client.embed_query(question)

with dbapi.connect(address="sandbox.hana.cloud.sap.internal", port=443) as conn:
    cur = conn.cursor()
    cur.execute(
        "SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
        "FROM SAP_DOCS_VECTORS "
        "ORDER BY SCORE DESC "
        "LIMIT 2",
        (json.dumps(query_vec),),
    )
    hits = cur.fetchall()

context_block = "\n".join([
    f"- [{title}] (score={score:.3f}): {content}"
    for title, content, score in hits
])

prompt = [
    ("system", "Answer concisely using only the retrieved documentation."),
    ("user", f"Context:\n{context_block}\n\nQuestion: {question}"),
]
ai_message = llm.invoke(prompt)

print("LangChain Model:", ai_message.response_metadata["model_name"])
print("Top Matches:", [f"{title} ({score:.3f})" for title, _, score in hits])
print("\nAnswer:")
print(ai_message.content)
```

:::

> [!RESULT]
> The console prints `LangChain Model: gpt-4o`, `Top Matches: ['AppRouter and OAuth 2.0 Security (0.988)', 'Multi-Target Applications on Cloud Foundry (0.507)']`, and the grounded answer returned in `ai_message.content`.

> [!TIP]
> When bulk-indexing multiple knowledge articles into **SAP HANA Cloud**, call `embeddings_client.embed_documents([doc1, doc2, ...])` to embed an entire list of strings in one call.

---

### Complete the Multi-Query Grounded Q&A Challenge {time=5m}

Put everything together by implementing a reusable helper function **`ask_sap_docs(question, top_k=2)`** that answers arbitrary enterprise questions against `SAP_DOCS_VECTORS`:

- Keep the exact function signature `def ask_sap_docs(question, top_k=2):`.
- Embed `question` with `openai.embeddings.create(model_name="text-embedding-3-small", input=question)`.
- Connect to **SAP HANA Cloud** with `dbapi.connect(...)` and select `TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE` from `SAP_DOCS_VECTORS`, ordered by `SCORE DESC`, using a parameterized `LIMIT ?` bound to `top_k`.
- Build a bulleted `context` string from the retrieved rows and call `openai.chat.completions.create(model_name="gpt-4o", messages=..., temperature=0.0)`.
- Return a dictionary with two keys: `{"titles": titles, "answer": completion.choices[0].message.content}`.

Replace the `# TODO` stub below and click :ui[Run Python (F9)]{type=button} to test both questions:

:::playground{runtime="python" title="Step 6: Grounded Q&A Helper Challenge"}

```python [main.py]
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.native import openai


def ask_sap_docs(question, top_k=2):
    # TODO: 1. Embed question with openai.embeddings.create(model_name="text-embedding-3-small", input=question)
    # TODO: 2. Query top_k rows from SAP_DOCS_VECTORS using COSINE_SIMILARITY and parameterized LIMIT ?
    # TODO: 3. Format context and call openai.chat.completions.create(model_name="gpt-4o", ...)
    # TODO: 4. Return {"titles": [...], "answer": ...}
    return {"titles": [], "answer": "TODO: implement ask_sap_docs"}


questions = [
    "How does SAP CAP define OData V4 services with CDS entities?",
    "How do I build Clean Core ABAP Cloud and RAP models?",
]

for q in questions:
    result = ask_sap_docs(q, top_k=2)
    print(f"Q: {q}")
    print(f"  Top titles: {result['titles']}")
    print(f"  Answer: {result['answer']}\n")
```

:::

> [!RESULT]
> Once implemented, your helper prints:
> - For the CAP question: `Top titles: ['SAP CAP OData V4 Services', 'Multi-Target Applications on Cloud Foundry']` followed by a grounded `[SAP Generative AI Hub (gpt-4o)]` answer.
> - For the ABAP Cloud question: `Top titles: ['Clean Core ABAP Cloud and RAP', 'Generative AI Hub on SAP AI Core']` followed by a grounded `[SAP Generative AI Hub (gpt-4o)]` answer.

When your console output matches, paste your `ask_sap_docs` implementation into the **Code Check** box below to complete the challenge.

:::hint
Start by computing `query_vec = openai.embeddings.create(model_name="text-embedding-3-small", input=question).data[0].embedding`, then execute `"SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE FROM SAP_DOCS_VECTORS ORDER BY SCORE DESC LIMIT ?"` with bind tuple `(json.dumps(query_vec), top_k)`.
:::

:::hint
Extract `titles = [title for title, _, _ in hits]`, join each row into `context = "\n".join([f"- [{title}] (score={score:.3f}): {content}" for title, content, score in hits])`, pass `context` and `question` to `openai.chat.completions.create(model_name="gpt-4o", messages=[...], temperature=0.0)`, and return `{"titles": titles, "answer": completion.choices[0].message.content}`.
:::

:::solution

```python
import json
from hdbcli import dbapi
from gen_ai_hub.proxy.native import openai


def ask_sap_docs(question, top_k=2):
    query_vec = openai.embeddings.create(
        model_name="text-embedding-3-small",
        input=question,
    ).data[0].embedding

    with dbapi.connect(address="sandbox.hana.cloud.sap.internal", port=443) as conn:
        cur = conn.cursor()
        cur.execute(
            "SELECT TITLE, CONTENT, COSINE_SIMILARITY(EMBEDDING, TO_REAL_VECTOR(?)) AS SCORE "
            "FROM SAP_DOCS_VECTORS "
            "ORDER BY SCORE DESC "
            "LIMIT ?",
            (json.dumps(query_vec), top_k),
        )
        hits = cur.fetchall()

    titles = [title for title, _, _ in hits]
    context = "\n".join([
        f"- [{title}] (score={score:.3f}): {content}"
        for title, content, score in hits
    ])

    completion = openai.chat.completions.create(
        model_name="gpt-4o",
        messages=[
            {"role": "system", "content": "Answer concisely using only the retrieved context."},
            {"role": "user", "content": f"Context:\n{context}\n\nQuestion: {question}"},
        ],
        temperature=0.0,
    )

    return {
        "titles": titles,
        "answer": completion.choices[0].message.content,
    }
```

:::

> [!TROUBLESHOOT] Missing SQL bind parameter or invalid `REAL_VECTOR` literal
> When your SQL query includes both `TO_REAL_VECTOR(?)` and `LIMIT ?`, pass a 2-element tuple `(json.dumps(query_vec), top_k)` to `cur.execute(...)`. Passing `query_vec` without `json.dumps(...)` or forgetting the second parameter raises a bind error in `hdbcli.dbapi`.
