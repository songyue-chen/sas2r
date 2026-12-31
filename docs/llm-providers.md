# LLM Provider Configuration & Authentication Guide

`sas2r` uses public chat constructors from the installed version of `ellmer` for
all AI workflows. Set `llm.provider` to the constructor name without `chat_`,
or use one of the sas2r aliases below. The [ellmer provider index](https://ellmer.tidyverse.org/reference/index.html#chatbots)
describes the connectors and their authentication requirements.

AI translation requires **ellmer 0.4.2 or newer**; **ellmer 0.5.0 or newer is
required for parallel translation**. With an older ellmer, sas2r translates one
program at a time. sas2r is checked against the minimum and current ellmer
releases without a provider account; confirm your own provider and model with
`sas_llm_probe()`.
Install or update it with `install.packages("ellmer")`, then restart R.
References to 0.4.2 below describe the minimum supported connector baseline,
not a requirement to install that exact version. Startup verification checks
explicit settings against your installed connector and selected model.

---

## 1. Provider IDs and Connection Settings

sas2r has a profile for each provider in this table. Use its Provider ID as `llm.provider`.

| Provider ID | ellmer Constructor | Auth Modes (`default`) | Required Selectors | Optional Selectors | Credential Environment Variables / Ambient Sources | Model Inventory (`sas_llm_models`) | Acceptance Level |
|---|---|---|---|---|---|---|---|
| `openai` | `ellmer::chat_openai` | `ambient`, `api_key` (`api_key`) | *(none)* | `base_url`, `credentials`, `api_key` | `OPENAI_API_KEY` (ellmer uses the key for authentication and sas2r reads it for audit redaction) | Available (`models_openai`) | Offline contract |
| `anthropic` | `ellmer::chat_anthropic` | `api_key` (`api_key`) | *(none)* | `base_url`, `credentials`, `api_key`, `cache` (`5m`/`1h`/`none`) | `ANTHROPIC_API_KEY` | Available (`models_anthropic`) | Offline contract |
| `bedrock` | `ellmer::chat_aws_bedrock` | `ambient` (`ambient`) | `region` **xor** `base_url` | `profile`, `cache` (`auto`/`5m`/`1h`/`none`) | `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_SESSION_TOKEN`; AWS SSO / IAM Identity Center / CLI credential chain (`aws sso login --profile <profile>`) | Available only with an explicit `region` and a non-inference-profile model; `inventory_unavailable` for inference profiles or a custom `base_url` | Offline contract + opt-in live smoke |
| `azure` | `ellmer::chat_azure_openai` | `ambient`, `api_key` (`ambient`) | `endpoint`, `api_version`; plus `api_key` when `auth_mode: api_key` | `credentials` | `AZURE_OPENAI_API_KEY`, `AZURE_CLIENT_SECRET`; Azure CLI / Entra ID / Managed Identity (`az login`) | Unavailable (no `models_*` export; deployment-based) | Offline contract + opt-in live smoke |
| `databricks` | `ellmer::chat_databricks` | `ambient` (`ambient`) | *(none)* | `workspace` | `DATABRICKS_TOKEN`; Databricks CLI profile, Workbench, or Connect (`databricks auth login --host <workspace>`). `DATABRICKS_HOST` is read for tenant identity only and is not a credential | Unavailable (no `models_*` export) | Offline contract |
| `deepseek` | `ellmer::chat_deepseek` | `api_key` (`api_key`) | *(none)* | `base_url`, `credentials`, `api_key` | `DEEPSEEK_API_KEY` | Available (`models_deepseek`) | Offline contract |
| `github` | `ellmer::chat_github` | `api_key` (`api_key`) | *(none)* | `base_url`, `models_base_url`, `credentials`, `api_key` | `GITHUB_PAT` | **Retired upstream.** GitHub Models was retired on 2026-07-30 and `ellmer` >= 0.5.0 makes `chat_github()`/`models_github()` defunct; `sas_llm()` and `sas_llm_models()` refuse the provider with `sas2r_llm_provider_retired` unless `ellmer` < 0.5.0 is installed (there: available by default; a custom chat `base_url` makes it `inventory_unavailable` unless `models_base_url` is also set) | Offline contract (ellmer 0.4.2); retirement refusal verified on current ellmer |
| `gemini` | `ellmer::chat_google_gemini` | `ambient`, `api_key` (`ambient`) | Under `auth_mode: api_key`, one of `api_key`, `credentials`, or `GOOGLE_API_KEY`/`GEMINI_API_KEY` present in the environment | `base_url`, `credentials`, `api_key` | `GOOGLE_API_KEY`, `GEMINI_API_KEY`, or Google Application Default Credentials (`gcloud auth application-default login`) | Available (`models_google_gemini`) | Offline contract |
| `vertex` | `ellmer::chat_google_vertex` | `ambient` (`ambient`) | `project_id`, `location` | *(none — `credentials` is declared but always rejected; Vertex uses ADC)* | `GOOGLE_APPLICATION_CREDENTIALS`; Google Application Default Credentials (`gcloud auth application-default login`) | Available (`models_google_vertex`) | Offline contract + opt-in live smoke |
| `ollama` | `ellmer::chat_ollama` | `none` (`none`) | `base_url` | *(none)* | `OLLAMA_API_KEY` is optional and resolved by ellmer | Available (`models_ollama`) | Offline contract |
| `posit` | `ellmer::chat_posit` | `ambient` (`ambient`) | *(none)* | `base_url`, `credentials`, `cache` (`5m`/`1h`/`none`) | None documented. `ellmer` owns the Posit OAuth / device sign-in cache | Available (`models_posit`) | Offline contract |
| `snowflake` | `ellmer::chat_snowflake` | `ambient` (`ambient`) | *(none)* | `account`, `credentials` | `SNOWFLAKE_TOKEN`, `SNOWFLAKE_PRIVATE_KEY`; Workbench or Connect viewer token. `SNOWFLAKE_ACCOUNT` and `SNOWFLAKE_USER` are identity selectors, not credentials | Unavailable (no `models_*` export) | Offline contract |

Every configuration must also name an explicit `model` or a `tiers` mapping; `sas2r` never inherits a library default.

### What the acceptance levels mean

- **Offline contract**: sas2r's own checks build the connection and request that
  ellmer expects, on the minimum and current ellmer releases, without a provider
  account. They do not show that your account, region, deployment or model
  accepts the request; run `sas_llm_models()` and `sas_llm_probe()` with your
  own credentials.
- **Opt-in live smoke**: the installed package also has a credentialed probe
  script for Bedrock, Azure or Vertex under
  `system.file("smoke", package = "sas2r")`. Each needs the corresponding
  `SAS2R_SMOKE_*` flag and provider settings.

### Other ellmer connectors

The installed ellmer release determines which connectors and connection selectors
are available. These connectors are available with the supported ellmer baseline.

| ellmer connector ID | Connection settings |
|---|---|
| `cloudflare` | `CLOUDFLARE_ACCOUNT_ID` and `CLOUDFLARE_API_KEY`. An explicit `account` requires ellmer 0.5.1 or newer. |
| `groq` | `GROQ_API_KEY`, optional `base_url`. |
| `huggingface` | `HUGGINGFACE_API_KEY`. |
| `lmstudio` | Optional `base_url` or `LMSTUDIO_BASE_URL`, defaulting to `http://localhost:1234`. Set `LMSTUDIO_API_KEY` if the server requires it. |
| `mistral` | `MISTRAL_API_KEY`. |
| `openai_compatible` | Required `base_url`, `OPENAI_API_KEY` or a key specific to the endpoint, or `auth_mode: none` for an unauthenticated server. |
| `openrouter` | `OPENROUTER_API_KEY`. |
| `perplexity` | `PERPLEXITY_API_KEY`, optional `base_url`. |
| `portkey` | `PORTKEY_API_KEY`, optional `base_url`; use the model identifier configured for your gateway. |
| `vllm` | Required `base_url` (server root or URL ending in `/v1`) and `VLLM_API_KEY`. |

Ellmer resolves environment credentials. Connectors that expose `api_key` or
`credentials` also accept those fields through an R configuration list.
`sas_llm_models()` uses a matching public inventory function when it can query
the configured endpoint and identity. OpenRouter's public catalog is available
with ellmer 0.5.1 or newer. It reports `inventory_unavailable` when
the installed ellmer version has no matching inventory or the inventory cannot
accept the selected endpoint or credential callback.

---

## 2. Configuration Examples (`_sas2r.yml`)

**Evaluate Gemini Flash or DeepSeek Flash first**, retaining reasoning and all
translation/review/repair checks. Frontier models remain available for programs
where the first model leaves material source-based findings. This is a practical
starting strategy, not a guarantee that any model is sufficient for every study.
For OpenAI users, start with GPT-5.6 Luna using the profile below.
Copy one complete `llm:` block; the model must be available to your account.

### Recommended starting settings

These are suggested YAML profiles, not automatic provider-specific package
defaults. Published output limits checked **November 17, 2026**. Startup
verifies explicit parameters against the installed connector and selected model.
For full-program translation, use the documented maximum output allowance when
the endpoint accepts it and input plus output fit the context window. This gives
reasoning and complete code more room without imposing a small common cutoff.

| Provider / model | Reasoning | `llm.max_output_tokens` | `llm.timeout_seconds` | Structured output |
| --- | --- | ---: | ---: | --- |
| Gemini / `gemini-3.8-flash` | `high` | 65536 | 900 | `fallback` |
| DeepSeek / `deepseek-flash` | Keep server thinking default; omit explicit effort on the documented ellmer route | 393216 | 1800 | `fallback` |
| OpenAI / `gpt-5.6-luna` | `high` | 128000 | 900 | `native` |
| Anthropic / `claude-sonnet-5` | `high` with adaptive thinking | 128000 (conditional; see below) | 900 | `fallback`; `cache: 1h` |

Use `tool_calling: native` and `max_tries: 1` with all four profiles. Leave
`temperature` and `top_p` unset. Output ceilings include reasoning where the
provider counts it. **Unused allowance is not billed** and a maximum does not
force a response to reach that length. More actual generation can still cost
more and take longer. The timeouts are starting values, not guarantees that a
model can emit its full ceiling before they expire. The package's unset timeout
default remains 300 seconds. A timeout is per HTTP attempt, not an inactivity
timer or a whole-translation deadline.

**Claude's full allowance is conditional:** sas2r streams its requests to
Anthropic, but the settings probe can only verify parameter acceptance. It cannot
establish reliable completion of very long responses. Read the
[Anthropic profile](#anthropic) before relying on its 128,000-token allowance.

For Vertex with the same Gemini model, start from the Gemini settings and supply
your project/location. Posit's Claude route can use the Claude settings. For
Azure, Bedrock, Databricks and Snowflake, use the actual deployment's supported
output limit and default reasoning; do not copy an explicit effort setting that
the connector cannot forward. Their examples below describe deployment-specific
connections, not current model recommendations: replace the illustrative model
IDs and 32768 allowances with values supported by your deployment. Start Ollama
at one concurrent translation and choose a reasoning/tool-capable model that
fits local memory. GitHub Models is
retired and is not recommended for new configurations.

For **every provider**, establish a checked baseline at
`max_parallel_translations = 1` in `sas_translate()`.

Then evaluate `2` concurrent program-or-macro workflows on the same inputs and
settings. Raise to `3` or `4` only when quality checks, endpoint quotas and memory
permit. Provider limits can depend on model, account, region and deployment;
there is no universal safe provider concurrency number. This setting counts whole
translation workflows, not translator/reviewer/fixer roles. Local execution and
repair remain serial. No CPU-count clamp is applied.

sas2r keeps each provider's own conversation history, including DeepSeek
reasoning content and Gemini thought signatures, across tool use and the final
answer. sas2r's own checks of parallel translation use no real provider or
study, so they show nothing about translation quality or time saved on yours:
compare a run at `max_parallel_translations = 1` with one at `2` on the same
programs.

On ellmer 0.5.0+, `usage_limits.max_calls` counts each request admitted within a
tool conversation and each finalization request, in either mode. This can reach
an old call ceiling sooner than ellmer 0.4.2, which retains legacy phase-level
metering in serial mode. Use `max_tries: 1` for individually accounted requests;
connector-internal retries with a larger value are not separate admissions.
If both `max_parallel_translations` and `max_tries` exceed 1, preflight and
translation stop before provider calls with instructions to set either value to 1.
The existing agent retry policy remains separately metered. See the
[usage evidence guide](migration-evidence.md#coverage-limits-and-reuse).

The `frontier` tier name in agent routing can map to a Flash model. It is a
configuration label, not an instruction to buy a particular model class.

### Adjust settings according to the result

- **Incomplete output:** inspect the finish reason and effective output allowance.
  Increase a too-small allowance within the model limit; also check context size.
  A summary covering multiple tool turns is not the size of one response. Do not
  accept partial code or lower reasoning automatically to obtain a completion.
- **Timeout:** allow more time for an otherwise valid long request, and check
  endpoint latency. Increasing retries can multiply both elapsed time and spend.
- **Rate limit / overload:** reduce concurrent translations and check the
  endpoint's request/token quotas. More parallel work can make throttling worse.
- **Unsupported/ignored settings:** follow the connector-specific profile and
  startup verification. A capability flag does not make a connector forward a
  parameter it cannot carry. Do not disable verification to force a request.
- **Tool/history errors:** confirm the installed connector can preserve the
  provider's required multi-turn state. Increasing timeout or tokens cannot fix
  a protocol mismatch. A tool-free connection probe does not verify this path.
- **Completed but incorrect output:** inspect source-based review findings and
  complete output values/metadata; consider a stronger model with the same checks.
  A stronger model does not replace a missing input or unsupported runtime feature.

`llm.max_output_tokens` sets the requested per-response allowance.
`budget.max_output_tokens` is an admission ceiling for that request; when both
are set, keep the budget ceiling at least as large as the requested allowance.
In strict dollar mode, sas2r reserves worst-case request costs before dispatch.
A larger output allowance can therefore cause a request to exceed the remaining
budget even when the eventual response might be short. Reservations are not
provider charges; concurrent requests share that same available budget.
Use run-level call, tool, time and dollar limits separately. An unknown monetary
cost is not zero cost or proof that a dollar ceiling can be enforced.

Sources: [Gemini model/settings](https://aistudio.google.com/docs/models/gemini-3.8-flash),
[Gemini quotas](https://aistudio.google.com/docs/rate-limits),
[DeepSeek request parameters](https://api-docs.deepseek.com/api/create-chat-completion/),
[DeepSeek thinking](https://api-docs.deepseek.com/guides/thinking_mode/),
[OpenAI Luna](https://developers.openai.com/api/docs/models/gpt-5.6-luna), and
[Claude Sonnet 5](https://platform.claude.com/docs/en/models/sonnet-5/overview).
The token ceilings are published model limits for these direct-provider routes;
timeouts and the choice to use those ceilings are sas2r recommendations, subject
to connector, context and account constraints.

Never commit literal API keys, tokens, or private secrets into `_sas2r.yml`. Always supply secrets via shell environment variables. Every configuration should specify an explicit `model` or `tiers` definition rather than relying on changing library defaults.

### OpenAI

**GPT-5.6 Luna is the recommended OpenAI starting model.** OpenAI describes it
as a model for cost-sensitive, high-volume workloads. It supports the Responses
API, function calling and structured output. `high` reasoning is supported;
the model's default is `medium`. The profile uses its **128,000-token** maximum
output allowance to leave room for reasoning and complete code.
The **900-second** timeout is our per-request recommendation. Verify translation
quality on representative programs with the same review and output checks.
Model specifications checked November 17, 2026 against the
[official Luna model documentation](https://developers.openai.com/api/docs/models/gpt-5.6-luna).

```bash
export OPENAI_API_KEY="sk-..."
```
```yaml
llm:
  provider: openai
  auth_mode: api_key
  model: gpt-5.6-luna
  reasoning_effort: high
  max_output_tokens: 128000
  capabilities:
    structured_output: native
    tool_calling: native
  timeout_seconds: 900
  max_tries: 1
```

### Anthropic

This profile uses **Claude Sonnet 5** (`claude-sonnet-5`), which Anthropic lists
as a legacy model. Sonnet 5 supports **128,000**
output tokens, including thinking; adaptive thinking is on by default and
`high` effort is supported. Keep sampling parameters unset and use adaptive
thinking, since manual extended-thinking budgets are rejected. See the
[model overview](https://platform.claude.com/docs/en/models/sonnet-5/overview)
and [migration guide for Sonnet 5.5](https://platform.claude.com/docs/en/models/sonnet-5-5/migration-guide).

**Before relying on the full allowance:** sas2r sends requests to Anthropic as a
stream, as Anthropic recommends for long requests. A request sent whole carries
nothing while the model works, and some networks close a connection that stays
silent; a streamed request carries the provider's keep-alive events instead. A
request for native structured output (`capabilities.structured_output: native`)
is the exception and is still sent whole. The profile below uses `fallback`, so
all of its requests are streamed. `timeout_seconds` still bounds each request
from start to finish. The profile requests the model maximum, but completion of
responses near that size has not been established on this route, so validate
representative requests before study use. The separate **300K batch
beta** is not this package's Messages API ceiling. See
[Anthropic's long-request guidance](https://platform.claude.com/docs/en/api/errors#long-requests).

```bash
export ANTHROPIC_API_KEY="sk-ant-..."
```
```yaml
llm:
  provider: anthropic
  auth_mode: api_key
  model: claude-sonnet-5
  reasoning_effort: high
  max_output_tokens: 128000
  capabilities:
    structured_output: fallback
    tool_calling: native
  cache: 1h
  timeout_seconds: 900
  max_tries: 1
```

### AWS Bedrock
Authenticate via AWS CLI / SSO prior to launching R (`aws sso login --profile clinical-dev`):
```yaml
llm:
  provider: bedrock
  auth_mode: ambient
  profile: clinical-dev
  region: us-east-1
  model: us.anthropic.claude-sonnet-4-6-v1:0
  cache: auto
  # ellmer 0.4.2 does not forward effort on this route; model defaults apply.
  # If explicitly requested high reasoning is required, use a supported route.
  max_output_tokens: 32768           # illustrative; replace with deployment maximum
  capabilities:
    structured_output: fallback
    tool_calling: native
    reasoning_effort: unsupported
  timeout_seconds: 900
  max_tries: 1
```

### Azure OpenAI
Authenticate via Azure CLI (`az login`) or set `auth_mode: api_key`:
```yaml
llm:
  provider: azure
  auth_mode: ambient
  endpoint: https://my-resource.openai.azure.com
  api_version: 2024-10-21
  model: my-reasoning-model-deployment
  # ellmer 0.4.2 does not forward effort on this route; model defaults apply.
  # If explicitly requested high reasoning is required, use a supported route.
  max_output_tokens: 32768           # illustrative; replace with deployment maximum
  capabilities:
    structured_output: fallback
    tool_calling: native
    reasoning_effort: unsupported
  timeout_seconds: 900
  max_tries: 1
```

### Databricks
Authenticate via Databricks CLI or environment variables (`DATABRICKS_HOST`, `DATABRICKS_TOKEN`):
```yaml
llm:
  provider: databricks
  auth_mode: ambient
  workspace: https://my-org.cloud.databricks.com
  model: databricks-claude-sonnet-4-6
  # ellmer 0.4.2 does not forward effort on this route; model defaults apply.
  # If explicitly requested high reasoning is required, use a supported route.
  max_output_tokens: 32768           # illustrative; replace with deployment maximum
  capabilities:
    structured_output: fallback
    tool_calling: native
    reasoning_effort: unsupported
  timeout_seconds: 900
  max_tries: 1
```

### DeepSeek

The profile requests **393,216 tokens**, the documented Chat Completions maximum.
Input plus generated tokens must still fit the model's context window. See the
[`max_tokens` API contract](https://api-docs.deepseek.com/api/create-chat-completion/).

```bash
export DEEPSEEK_API_KEY="sk-..."
```
```yaml
llm:
  provider: deepseek
  auth_mode: api_key
  model: deepseek-flash              # or deepseek-v4-pro
  # DeepSeek currently defaults to thinking enabled, high effort.
  # ellmer 0.4.2 does not forward reasoning_effort on this route.
  max_output_tokens: 393216
  capabilities:
    structured_output: fallback
    tool_calling: native
    reasoning_effort: unsupported    # connector limitation; thinking is not disabled
  timeout_seconds: 1800
  max_tries: 1
```

DeepSeek uses `structured_output: fallback` on this sas2r/ellmer Chat Completions
route. Native-schema support on another DeepSeek API is not evidence that this
route accepts sas2r's structured-output request.

DeepSeek currently defaults to thinking enabled with high effort; the profile
relies on that [documented server default](https://api-docs.deepseek.com/guides/thinking_mode/).
ellmer 0.4.2 drops an explicit `reasoning_effort` on this route, so do not mark
that parameter supported to try to enable it. The `unsupported` declaration
above describes the connector and does not disable the model's thinking.

Model names checked September 12, 2026: `deepseek-flash` serves
DeepSeek-V4.1-Flash. `deepseek-v4-flash` and `deepseek-v4-flash-vision-exp` are
temporary aliases for it; `deepseek-v4-pro` remains available. The older
`deepseek-chat` and `deepseek-reasoner` names were scheduled for discontinuation
on July 24, 2026 and should not be used in new configurations. Use the current
[model list](https://api-docs.deepseek.com/quick_start/pricing/) and
[developer changelog](https://api-docs.deepseek.com/updates/) when updating a study.
The provider registry passes the configured model name to ellmer, so a new model
name does not require a sas2r code change.

### GitHub Models
> **Retired upstream.** GitHub Models was retired on 2026-07-30, and `ellmer`
> 0.5.0 made `chat_github()` and `models_github()` defunct. This provider only
> works with `ellmer` 0.4.2-0.4.x; on newer `ellmer`, `sas_llm()` refuses it
> with a `sas2r_llm_provider_retired` error before any request is built.
```bash
export GITHUB_PAT="ghp_..."
```
```yaml
llm:
  provider: github
  auth_mode: api_key
  model: gpt-4o                  # historical connection example, not a reasoning profile
  capabilities:
    structured_output: native
    tool_calling: native
```

### Google Gemini API
```bash
export GEMINI_API_KEY="..." # or GOOGLE_API_KEY
```
```yaml
llm:
  provider: gemini
  auth_mode: api_key
  model: gemini-3.8-flash
  reasoning_effort: high
  max_output_tokens: 65536
  capabilities:
    structured_output: fallback
    tool_calling: native
  timeout_seconds: 900
  max_tries: 1
```

### Google Vertex AI
Authenticate via ADC (`gcloud auth application-default login`):
```yaml
llm:
  provider: vertex
  auth_mode: ambient
  project_id: my-gcp-project
  location: us-central1
  model: gemini-3.8-flash
  reasoning_effort: high
  max_output_tokens: 65536
  capabilities:
    structured_output: fallback
    tool_calling: native
  timeout_seconds: 900
  max_tries: 1
```

### Ollama (Local)
This is a connection example, not a recommended reasoning profile. The shown
Llama model does not establish support for configurable thinking. Ollama's
reasoning and output-limit behavior depends on the served model and connector;
verify both before declaring their capabilities. Do not copy the cloud effort
flags onto an arbitrary local model.
```yaml
llm:
  provider: ollama
  auth_mode: none
  base_url: http://localhost:11434
  model: llama3.1:8b
  capabilities:
    structured_output: fallback
    tool_calling: native
```

### Posit AI
Authenticate via Posit Workbench/Connect OAuth.
Use this profile only when your deployment offers Sonnet 5 and its full allowance;
the [Anthropic long-response qualification](#anthropic) also applies.

```yaml
llm:
  provider: posit
  auth_mode: ambient
  model: claude-sonnet-5           # selects ellmer's Anthropic route
  reasoning_effort: high
  max_output_tokens: 128000
  capabilities:
    structured_output: fallback
    tool_calling: native
  cache: 1h
  timeout_seconds: 900
  max_tries: 1
```

### Snowflake Cortex
Authenticate via Snowflake ambient credentials:
```yaml
llm:
  provider: snowflake
  auth_mode: ambient
  account: my-org-account
  model: claude-sonnet-4-6
  # ellmer 0.4.2 does not forward effort on this route; model defaults apply.
  # If explicitly requested high reasoning is required, use a supported route.
  max_output_tokens: 32768           # illustrative; replace with deployment maximum
  capabilities:
    structured_output: fallback
    tool_calling: native
    reasoning_effort: unsupported
  timeout_seconds: 900
  max_tries: 1
```

---

### Other ellmer connectors

For a local OpenAI-compatible server, set its URL and a model served by that
endpoint. Choose a model with tool calling for translation, review and repair.
Use `fallback` for a model that can return JSON as text, or `native` if the
connector and model both support schema-constrained responses.

```yaml
llm:
  provider: openai_compatible
  base_url: http://localhost:8000/v1
  auth_mode: none
  model: your-served-model
  capabilities:
    tool_calling: native
    structured_output: fallback
```

## 3. Pre-Flight Verification (`sas_llm_models` and `sas_llm_probe`)

Validate your provider configuration and connectivity before initiating translations:

```r
cfg <- sas2r::sas_config("_sas2r.yml")

# 1. Discover available models (read-only, when provider supports inventory)
models <- sas2r::sas_llm_models(cfg)
print(models)

# 2. Probe connection and structured-output support (minimal request).
llm <- sas2r::sas_llm(cfg)
probe <- sas2r::sas_llm_probe(llm, tier = "frontier")
print(probe)
```

`sas_llm()` is the supported constructor for the adapter passed to
`sas_translate()` as its `llm` argument. It reads the same
`llm:` mapping shown above, contacts no network, and leaves credentials with
`ellmer`.

### Inventory vs. Probe Semantics
- **`sas_llm_models()`**: Queries the provider inventory endpoint where supported. An `inventory_unavailable` status indicates the provider does not expose an inventory endpoint (e.g. Azure, Databricks, Snowflake) or uses custom inference profiles; it does **not** indicate an empty model list.
- **`sas_llm_probe()`**: Tests authentication, endpoint reachability, structured output, and forwarding of explicitly configured parameters. It uses the configured output ceiling, or 2048 tokens when effort is configured, otherwise 32. A standalone ping does not perform the startup negative control or populate its cache. The ping carries no tools, so it does **not** exercise tool calling; a model that answers the probe may still lack tool support, which surfaces at the first tool-using phase. The attempt is ledgered only when you pass a `usage_budget` carrying a `ledger_path`, as a translation run does through its shared budget. The probe may invoke provider-managed authentication, including device login.

---

## 4. Usage Ledger & Budget Policy

Every LLM attempt (translation, review, repair, tool calls, and probes) reserves policy limits immediately before transport and appends audit records to `<out_dir>/.sas2r/usage.jsonl`, where `<out_dir>` is the translation's output directory.

### Default Observe Mode
Without an explicit `budget:` block in `_sas2r.yml`, the default policy is:
```yaml
budget:
  mode: observe
  max_usd: Inf
```
In `observe` mode, requests execute without a dollar limit while all token dimensions, timestamps, and cost provenances are logged.

### Optional Enforceable Limits
Every ceiling defaults to `Inf`: without one, nothing stops a run. The examples
keep every limit commented out so a run finishes without interruption. Uncomment
the ones you want, knowing the run stops when that limit is reached:
```yaml
# budget:                               # uncomment to enforce limits; the run stops when one is reached
#   mode: soft                          # observe | soft | strict
#   max_usd: 10.00                      # halts new requests once recorded spend reaches this
#   max_retries: 2                      # sas2r-level retries (see note below)
#   max_calls: 700                      # total requests; varies by model and study
#   max_tool_calls: 700                 # total tool executions; varies by model and study
#   max_wall_time: 14400                # seconds, whole run
#   max_output_tokens: 393216           # per-request admission ceiling; must be
#                                       # >= llm.max_output_tokens when both are set
#   max_request_bytes: 1048576
#   max_request_chars: 500000
#   max_input_tokens: 128000
```
- **`mode: soft`**: Halts subsequent requests once cumulative recorded spend reaches `max_usd`.
- **`mode: strict`**: Enforces strict upfront output token reservations against locked organization rate cards.
- **Ceilings:** every limit is commented out by default so translation finishes without interruption. Uncomment a limit to enforce it; the run stops when it is reached. Requests and tool executions per program or macro vary by model, reasoning setting and study; size ceilings from a completed run's usage summary (the report's Resource Usage section).

> **Dollar enforcement requires known cost or usable pricing.** Unknown cost
> cannot be treated as zero or used to certify a dollar limit. Strict mode needs
> a usable rate card for upfront reservations; use non-dollar call, tool and time
> ceilings as well when pricing is unavailable.

> **Two retry layers exist.** `budget.max_retries` counts sas2r-level retries.
> `llm.max_tries` controls transport attempts inside ellmer. sas2r defaults that
> setting to **1**; keep it at 1 for parallel translation so hidden transport
> retries do not bypass per-attempt coordination. If both `max_tries` and
> `max_parallel_translations` exceed 1, startup stops and asks you to set one to 1.

Each agent invocation retries brief rate limits, timeouts and connection
failures up to twice by default. Set `options(sas2r.agent_transient_retry_limit = 0L)`
to disable those retries. Time spent on failed calls and backoff counts
against a retry allowance of 300 seconds or the configured HTTP timeout,
whichever is shorter. This stops new retries. A request already in progress
can still run to its HTTP timeout. Run-wide limits continue to apply.

Source mismatch reviews run in sequence. After two consecutive transient
provider failures or ten minutes of failed calls and backoff in one review, sas2r
skips the remaining requests for that pass. An inconclusive answer from a
working provider does not count toward this cutoff.

### Cost Provenance
`sas2r` records cost under five provenance states: `billed_amount`, `contract_estimate`, `catalog_estimate`, `incomplete_estimate`, or `unknown`. `sas2r` owns no built-in fallback price table; unknown pricing remains `unknown` and is never estimated from arbitrary hard-coded rates.

Per-agent tool limits are separate from run-level `usage_limits`. The shipped
translator, reviewer and fixer each allow 30 tool calls per invocation, shared
across their tools. A run reporting `max_tool_calls=unlimited` still has these
agent limits. See [agent tool limits](running-migrations.md#agent-tool-limits)
for role overrides and the behavior when an allowance is exhausted.

---

## 5. Model Capabilities & Fallbacks

### Declaring what your endpoint supports (`capabilities:`)

Capabilities resolve to `supported`, `unsupported`, or `unknown`. Startup can
verify explicitly requested model parameters. Structured output and tool calling
still require declarations; the runner does not assume them on `unknown`. No provider in the registry ships a `tool_calling`
default other than `unknown`, so unless you declare it, every agent unit is
skipped with a `tool_calling_unavailable` flag and the run still exits
successfully:

```yaml
llm:
  provider: deepseek
  model: deepseek-flash
  capabilities:
    tool_calling: native        # required to run the agent layer at all
```

Declare only what the selected model **and connector** support. DeepSeek uses
`fallback` on the current Chat Completions route; do not infer native-schema
support from another API or provider.

### Reasoning support in the recommended profiles

Connector mappings checked on ellmer 0.4.2; the Sonnet 5 adaptive-thinking mapping
also checked on installed ellmer 0.5.0 on September 18, 2026:

| Provider/route | What happens to `reasoning_effort: high` |
|---|---|
| OpenAI, GPT-5.6 Luna | Forwarded to the Responses API reasoning effort. |
| Anthropic, Claude Sonnet 5 | Enables `thinking: {type: adaptive}` and `output_config.effort: high`. |
| Gemini / Vertex, Gemini 3 thinking models | Forwarded as `thinkingConfig.thinkingLevel: high`. |
| Posit, Claude route | Uses the Anthropic mapping above. Posit's OpenAI-compatible route drops effort. |
| DeepSeek | Dropped by this connector. Current DeepSeek models default to thinking enabled at high effort. |
| Azure / Bedrock / Databricks / Snowflake | Dropped by these connectors; only endpoint/model defaults apply. |
| Ollama | Model-dependent; the connection example is not a verified reasoning profile. |
| GitHub | Retired; do not start new translation runs with it. |

Sources for model behavior:
[OpenAI Luna](https://developers.openai.com/api/docs/models/gpt-5.6-luna),
[Gemini thinking](https://aistudio.google.com/docs/thinking?generate-content=true),
[Claude thinking](https://platform.claude.com/docs/en/build-with-claude/thinking-steering-and-cost),
[DeepSeek thinking](https://api-docs.deepseek.com/guides/thinking_mode/).
Use reasoning-capable models in every active `tiers` entry: declarations are
shared across tiers, while startup verification checks each active model separately. These settings encourage reasoning; they do not prove
SAS-to-R equivalence. Defaults can change, and a withheld effort setting does not mean reasoning is off.

### Automatic startup settings verification

`sas_translate()` checks each active agent's explicitly configured parameters
before starting agent work.
Set the desired level and output allowance; sas2r applies verified capabilities
in memory without rewriting `_sas2r.yml`:

```yaml
llm:
  reasoning_effort: high
  max_output_tokens: 128000 # Luna/Sonnet limit; use the selected model's value
```

This fragment belongs inside a complete provider profile above. Keep the
`structured_output` and `tool_calling` declarations: the settings probe is a
structured ping with no tools, so it does not discover tool support.

- **Unknown reasoning support:** sas2r sends an invalid effort level, requires a
  provider rejection identifying that setting, then tests the exact requested
  level. An endpoint accepting the invalid level may be ignoring the field, so
  the run stops with support still unknown. An independently verified
  `supported` override skips this negative control, but still requires the
  positive settings ping.
- **Known unsupported:** the run stops before anything is sent when you request
  the setting. An ellmer warning that a required parameter is being ignored also
  stops the run.
- **Accepted settings:** the run continues with those values. Required settings
  are never removed during the optional-parameter retry. Rejection later in
  translation also stops the run.
- **Timeout, authentication failure, truncation, or exhausted probe budget:**
  sas2r does not infer unsupported capability or cache a success. Transient
  failures are retried a limited number of times; unresolved checks stop the run.

A fresh adapter probes once per distinct active model/settings profile. Successful
checks are cached only in that adapter session, keyed by endpoint, model, API and
ellmer versions, capability declarations, and exact parameter values. A new
`sas_llm()` adapter starts fresh. Startup logs `probing`, `verified`, `cached`, or
`provider_defaults`; requested/effective values are recorded in
`<out_dir>/.sas2r/llm_log.jsonl`. Probe attempts use the same usage ledger and
budget as translation. An already exhausted run budget permits no probe or agent
calls. `sas_preflight()` and constructing `sas_llm()` remain offline.

Explicit `temperature` and `top_p` settings are also tested and required. An agent
spec overrides project parameter defaults where it speaks; the shipped
`temperature: 0` remains optional unless temperature was explicitly configured.
An unknown capability may therefore still withhold that implicit default, which
is recorded as `withheld_parameters` in the audit log.

These checks establish connector forwarding and request acceptance, not the
amount or quality of a model's internal reasoning. The negative control applies
to reasoning; acceptance of other parameters does not prove their semantics on
an arbitrary compatible endpoint. DeepSeek on ellmer 0.4.2 must use its server
reasoning default because that connector cannot forward an explicit effort.

Upgrading to ellmer 0.5.0 does not remove that DeepSeek limitation: its
[versioned parameter mapping](https://github.com/tidyverse/ellmer/blob/v0.5.0/R/provider-deepseek.R#L69-L83)
includes `max_tokens` but omits `reasoning_effort`. The startup check therefore
applies on both versions.

Token summaries distinguish known total input/output usage from cached and
reasoning categories. Reasoning is already included in total output where the
provider counts it there; unavailable usage remains unknown. See the
[usage evidence guide](migration-evidence.md#coverage-limits-and-reuse).

### Request timeout and retries (`timeout_seconds`, `max_tries`)

Each HTTP request is bounded by ellmer's `ellmer_timeout_s` option, defaulting
to 300 seconds, with `ellmer_max_tries` limiting HTTP attempts; sas2r defaults to 1. A
single long model response can exceed the timeout and fail mid-stream with
`sas2r_llm_timeout`. Increasing `max_tries` adds
transport attempts beneath sas2r retries and can multiply elapsed time and spend.
Values above 1 require `max_parallel_translations = 1`; incompatible
effective settings raise a startup configuration error.

For ellmer adapters, report explanations and package bug triage use one
transport attempt and default to 120 seconds. An explicit `timeout_seconds`
applies up to 300 seconds for these requests. Preflight diagnosis keeps its
120-second ceiling.

A request can also be ended from outside before its timeout: a proxy, VPN or
firewall that closes a connection after a fixed time, or a time limit at the
provider. These failures are recorded as `sas2r_llm_transport_error`. When
several of them end at the same elapsed time, the run summary says so under
"Requests cut short", with the elapsed time and the configured limit. Requests
to Anthropic are streamed and are less exposed; requests to other providers are
sent whole.

```yaml
llm:
  timeout_seconds: 900     # per HTTP request, not per run
  max_tries: 2             # ellmer-level attempts per request
```

`timeout_seconds` applies to one HTTP request; bound total runtime with
`budget: max_wall_time:`. `max_tries` is the ellmer-level companion to
`budget: max_retries:`. The settings limit different retry layers; increasing
both can multiply attempts and spending.

### Other behaviour

- If a provider rejects structured JSON output natively, `sas2r` seamlessly falls back to schema-guided repair prompts.
- All credential values, tokens, and authorization headers are redacted from console output, logs, and the usage ledger.

---

## 5. Data & Model Privacy Boundary

`sas2r` maintains a declared, bounded boundary between local data and remote language models:

- **Default Model Evidence**: Source and generated code, input schema metadata, helper interfaces and execution diagnostics. Reference comparison summaries, digests, values and reports do not enter code-writing requests or tools; project overrides cannot restore the comparison tool.
- **Agent evidence**: Both `code_only` and the legacy `bounded` policy exclude dataset row numbers, subject identifiers, key values, cell values, previews and raw runtime messages. Focused investigation receives only approved aggregate patterns; fixers and candidate acceptance remain reference-blind. Full comparisons stay local. See [model privacy](model-privacy.md).
- **Data Residency**: All dataset reading, writing, and execution take place in local R processes on your infrastructure; confirm the endpoint you configure meets your enterprise data residency obligations.

Source code and comments can themselves contain patient information. Raw runtime messages stay local.
`code_only` does not de-identify them. Read the [full privacy guidance](model-privacy.md).
