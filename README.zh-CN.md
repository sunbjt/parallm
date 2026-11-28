# parallm

<!-- badges: start -->
[![R](https://img.shields.io/badge/R-%E2%89%A5%204.1-blue)](https://www.r-project.org/)
<!-- badges: end -->

`parallm` 是一个轻量级 R 包，提供统一接口并发调用国内外主流大语言模型 API，**对国内厂商提供一等支持**，并兼顾国际主流模型及本地 OpenAI 兼容服务。

底层基于 `httr2` 的 curl multi 并发请求引擎，内置批处理调度、指数退避重试（支持 `Retry-After`）、速率限制、结构化 JSON 输出、多模态图片输入、文本 Embedding、断点续跑 JSONL 日志、结果缓存与 Token 用量统计。

English documentation is available in [README.md](README.md)。

## 核心特性

- **内置 21 家服务商注册表**：覆盖国内厂商（`deepseek`、`qwen`、`zhipu`、`moonshot`、`ark`、`siliconflow`、`minimax`、`qianfan`、`hunyuan`、`stepfun`、`spark`）、国际厂商（`openai`、`anthropic`、`gemini`、`openrouter`、`groq`、`mistral`、`xai`、`together`）及本地/自定义端点（`ollama`、`custom`），支持通过 `llm_models()` 在线查询可用模型列表。
- **高并发批处理**：支持逐行映射模式（map mode）与多行打包模式（pack mode），真实生效的 `max_active` 并发控制、可选 `rpm` 限流、`dry_run = TRUE` 请求预览及 `bind = TRUE` 原表列回拼。
- **容错与断点续跑**：自动重试临时性网络/HTTP 错误；支持按波次批量写入只追加型 JSONL 日志（`journal`），中断后重跑自动跳过已完成请求；支持行级错误保留（`on_error = "continue"`）或遇错即停（`"stop"`）。
- **结构化输出**：在支持的厂商上自动启用原生 `json_object` / `json_schema` 参数，其余厂商自动注入系统提示词约束并附带本地 schema 校验，支持 `json_retries` 自动修复重试、Markdown 代码围栏清理与 `flatten_json` 列展开。
- **Embedding 与多模态**：`llm_embed()` 批量生成向量并返回带 `as.matrix()` 方法的 `parallm_embedding` 对象；`llm_image()` 支持本地图片文件与 URL 输入。
- **Token 用量统计**：统一解析各厂商返回的 Token 用量（输入、输出、总计及缓存命中 Token），通过 `llm_usage()` 一键汇总。

## 安装

从 GitHub 安装：

```r
# install.packages("remotes")
remotes::install_github("sunbjt/parallm")
```

或从本地源码包 / 开发目录安装：

```r
install.packages("parallm_0.1.0.tar.gz", repos = NULL, type = "source")

# 开发模式加载
pkgload::load_all("/path/to/parallm")
```

核心依赖：`httr2`、`jsonlite`、`cli`、`rlang`、`glue`、`tibble`、`digest`。

## 快速开始

推荐通过 `llm_config()` 一次性指定 `provider`、`model` 与 `api_key`，之后在 `llm_chat()` 和 `llm_batch()` 中直接复用配置对象：

```r
library(parallm)

cfg <- llm_config(
  provider = "qwen",
  model    = "qwen4-max",
  api_key  = Sys.getenv("DASHSCOPE_API_KEY")
)

# 单次对话
r <- llm_chat("用一句话解释 PageRank。", config = cfg)
cat(r$text)
r$usage   # prompt / completion / total tokens

# 多轮追问
msgs <- llm_append(list(llm_message("user", "用一句话解释 PageRank。")),
                   r, prompt = "再举一个实际应用场景。")
r2 <- llm_chat(messages = msgs, config = cfg)

# 数据框批量并发调用
df <- data.frame(
  id   = 1:6,
  name = c("PageRank", "Transformer", "LoRA", "RAG", "梯度下降", "扩散模型")
)
res <- llm_batch(
  df,
  prompt     = "用中文解释这个概念：{name}",
  system     = "回答简洁准确。",
  config     = cfg,
  max_active = 6,
  journal    = "out/journal.jsonl"
)

res[, c("id", "text", "total_tokens", "error")]
llm_write_jsonl(res, "out/concepts.jsonl")
```

### 切换服务商

切换模型厂商只需修改 `provider`、`model` 与 `api_key`，对应的 `base_url`、鉴权方式与报文适配器会自动从注册表匹配：

```r
cfg_deepseek <- llm_config("deepseek",  model = "deepseek-chat",   api_key = Sys.getenv("DEEPSEEK_API_KEY"))
cfg_ark      <- llm_config("ark",       model = "ep-xxxxxxxx",     api_key = Sys.getenv("ARK_API_KEY"))
cfg_openai   <- llm_config("openai",    model = "gpt-4o-mini",     api_key = Sys.getenv("OPENAI_API_KEY"))
cfg_claude   <- llm_config("anthropic", model = "claude-opus-5-5", api_key = Sys.getenv("ANTHROPIC_API_KEY"))
```

如使用中转代理或私有网关，可通过 `base_url` 参数或 `options(parallm.base_url.<provider> = ...)` 覆盖默认端点地址。

## 鉴权与密钥解析

显式传入 `api_key` 时，包不会再读取任何环境变量或会话选项，避免隐式密钥歧义。当省略 `api_key`（`NULL`）时，按以下优先级查找：

1. `getOption("parallm.key.<provider>")`
2. 该服务商内置的环境变量候选列表（可通过 `llm_providers()$key_env` 查看）

| 配置方式 | 示例 |
|---|---|
| 显式传入（推荐） | `llm_config(..., api_key = my_key)` |
| 会话级选项 | `options(parallm.key.ark = my_key)` |
| 环境变量回退 | `Sys.setenv(ARK_API_KEY = "...")` 且省略 `api_key` |
| 自定义环境变量名 | `llm_provider_add(..., api_key_env = "MY_KEY_NAME")` |

密钥在所有 `print()` 输出、报错信息及 `llm_last_request()` 中均会被脱敏隐藏。可使用以下函数排查密钥来源与连通性：

```r
llm_key("ark")$source
llm_test("ark", embed = TRUE)
```

## 批量处理模式

### 映射模式（Map mode，默认 `batch_size = 1`）

每行输入对应一次请求，支持 `glue` 模板字符串或自定义函数：

```r
# 先用 dry_run = TRUE 预览渲染后的提示词与请求体（不发请求）
llm_batch(df, prompt = "总结以下概念：{name}", config = cfg, dry_run = TRUE)

# 正式并发执行，并用 bind = TRUE 将原数据框列直接拼回结果表
res <- llm_batch(
  df,
  prompt     = "总结以下概念：{name}",
  config     = cfg,
  max_active = 10,
  rpm        = 120,
  bind       = TRUE
)
```

### 打包模式（Pack mode，`batch_size > 1`）

当单条输入较短时，可以考虑打包模式，能够节省 system token 用量，且不容易触达模型厂商的 RPM（每分钟请求数）上限。

以设置 `batch_size = 20` 为例，100 条输入会合并为 5 次请求，再按 `pack_key` 将返回的 JSON 数组拆回各行（模板模式下各行默认以换行符拼接）：

```r
res <- llm_batch(
  df,
  prompt     = "{id}. {name}",
  system     = "用一句话解释每个概念，返回包含 id 和 text 字段的 JSON 数组。",
  config     = cfg,
  batch_size = 20,
  pack_key   = "id"
)

res$text
res$json[[1]]
attr(res, "usage_total")$total_tokens
```

> 打包模式下 Token 用量记在每个分块的第一行中，整批汇总指标保存在 `attr(res, "usage_total")` 中。如需在每个分块内自定义拼接格式（如传入自定义 `function(chunk)`），可参见示例脚本 `inst/examples/translate-concepts.R`。

### 结构化 JSON 输出

传入 `json = TRUE` 启用 JSON 对象模式，或传入 `schema` 启用 JSON Schema 约束（支持的厂商走原生参数，其余自动回退到系统提示词约束，并在本地按 `schema` 做字段与类型校验）。设置 `json_retries > 0` 可在解析或校验失败时自动追问修复，配合 `flatten_json = TRUE` 可直接将标量字段展开为结果表列：

```r
schema <- list(
  type = "object",
  properties = list(
    sentiment = list(type = "string", enum = c("pos", "neg", "neutral")),
    score     = list(type = "number")
  )
)

texts <- c("非常好用", "体验很差", "中规中矩")
out <- llm_batch(
  texts,
  system       = "判断输入文本的情感。",
  provider     = "deepseek",
  model        = "deepseek-chat",
  api_key      = Sys.getenv("DEEPSEEK_API_KEY"),
  schema       = schema,
  json_retries = 1,
  flatten_json = TRUE
)

out$sentiment
out$score
```

## Embedding 与多模态输入

```r
# 文本 Embedding
emb <- llm_embed(
  c("gradient descent", "attention"),
  provider = "qwen",
  model    = "text-embedding-v4",
  api_key  = Sys.getenv("DASHSCOPE_API_KEY")
)
mat <- as.matrix(emb)

# 多模态图片输入（本地路径或 URL；本地图片会自动转为 base64 data URI）
llm_chat(
  "这张图说明了什么？",
  provider = "qwen",
  model    = "qwen3-vl-plus",
  api_key  = Sys.getenv("DASHSCOPE_API_KEY"),
  images   = "chart.png"
)
```

## 支持的服务商

| id | 厂商 | 默认模型 | 内置环境变量候选（按顺序） |
|---|---|---|---|
| `deepseek` | DeepSeek | `deepseek-chat` | `DEEPSEEK_API_KEY`, `deepseek_API_KEY` |
| `qwen` | 阿里云百炼 DashScope | `qwen3.7-flash` | `DASHSCOPE_API_KEY`, `ALIYUN_API_KEY`, `aliyun_key`, `aliyun_plan` |
| `zhipu` | 智谱 GLM | `glm-4.6` | `ZHIPUAI_API_KEY`, `ZHIPU_API_KEY`, `GLM_API_KEY` |
| `moonshot` | 月之暗面 Kimi | `kimi-k2-0905-preview` | `MOONSHOT_API_KEY`, `KIMI_API_KEY` |
| `ark` | 火山方舟 豆包 | `doubao-seed-1-6-250915` | `ARK_API_KEY`, `VOLCENGINE_API_KEY`, `huoshan_plan` |
| `siliconflow` | 硅基流动 | `deepseek-ai/DeepSeek-V3` | `SILICONFLOW_API_KEY` |
| `minimax` | MiniMax | `MiniMax-M2` | `MINIMAX_API_KEY` |
| `qianfan` | 百度千帆 | `ernie-4.5-turbo-128k` | `QIANFAN_API_KEY`, `BAIDU_API_KEY` |
| `hunyuan` | 腾讯混元 | `hunyuan-turbos-latest` | `HUNYUAN_API_KEY`, `TENCENT_API_KEY` |
| `stepfun` | 阶跃星辰 | `step-3` | `STEPFUN_API_KEY` |
| `spark` | 讯飞星火 | `4.0Ultra` | `SPARK_API_KEY`, `XFYUN_API_KEY` |
| `openai` | OpenAI | `gpt-4o-mini` | `OPENAI_API_KEY` |
| `anthropic` | Anthropic Claude | `claude-opus-5-5` | `ANTHROPIC_API_KEY` |
| `gemini` | Google Gemini | `gemini-2.5-flash` | `GEMINI_API_KEY`, `GOOGLE_API_KEY` |
| `openrouter`, `groq`, `mistral`, `xai`, `together` | 聚合与国际平台 | 见 `llm_providers()` | 各自的 `*_API_KEY` |
| `ollama` | 本地 Ollama / vLLM / LM Studio | `qwen2.5:7b` | 无需密钥（支持 `OLLAMA_HOST`） |
| `custom` | 任意 OpenAI 兼容端点 | 需指定 `base_url` | `LLM_API_KEY`, `CUSTOM_API_KEY`, `TEACHER_API_KEY`, `OPENAI_API_KEY` |

支持常用别名自动解析：`dashscope` / `bailian` → `qwen`，`kimi` → `moonshot`，`doubao` / `volcengine` → `ark`，`glm` → `zhipu`，`claude` → `anthropic`，`local` / `vllm` → `ollama`。

如需在线查看某个服务商当前可用的模型列表，可调用 `llm_models()`（支持通过 `filter` 按关键词过滤）：

```r
llm_models("qwen", filter = "flash", api_key = Sys.getenv("DASHSCOPE_API_KEY"))
```

如需添加自定义代理或私有部署端点，可使用 `llm_provider_add()`：

```r
llm_provider_add(
  "myproxy",
  base_url      = "https://proxy.example.com/v1",
  api_key_env   = "MY_PROXY_KEY",
  default_model = "gpt-4o-mini",
  persist       = TRUE
)
```

### 厂商使用说明

- **阿里云百炼 Token Plan（`sk-sp-` 密钥）**：需显式指定 Token Plan 的 `base_url`：
  ```r
  llm_config(
    provider = "qwen",
    base_url = "https://token-plan.cn-beijing.maas.aliyuncs.com/compatible-mode/v1",
    api_key  = Sys.getenv("aliyun_plan")
  )
  ```
- **火山方舟（`ark`）**：若使用推理接入点，`model` 需填写控制台中的接入点 ID（如 `ep-xxxxxxxx`）；旧版代码专用向量端点可通过 `base_url = "https://ark.cn-beijing.volces.com/api/coding/v3"` 覆盖使用（纯视觉多模态向量模型不在文本 `llm_embed()` 范围内）。

## 断点续跑、缓存与用量统计

```r
# 查看与压缩断点续跑日志
llm_journal("out/journal.jsonl")
llm_journal_compact("out/journal.jsonl")

# 开启本地响应缓存，相同请求直接复放
llm_batch(df, prompt = "{name}", config = cfg, cache = TRUE)

# 提取 Token 用量汇总
llm_usage(r)
llm_usage(res)
```

单个请求失败时不会丢失其它正常结果，失败行会在返回表中记录具体的 `error`（如 `HTTP 429: ...`、`max_tokens`、`json_parse_failed: ...`）；若设置 `on_error = "stop"`，会在首个出错波次后中止执行，已完成波次均已保留在 `journal` 中以便续跑。

## 使用说明与限制

- **无硬编码默认厂商**：必须显式传入 `provider` 或提前设置 `options(parallm.provider = "...")`。
- **同步与批处理定位**：v0.1.0 不包含流式输出（SSE）与 tool calling；厂商特有字段可通过 `extra_body` / `extra_headers` 透传。
- **网络代理**：直连海外服务商若需代理，可通过 `llm_config(proxy = ...)`、`options(parallm.proxy = ...)` 或环境变量 `HTTPS_PROXY` 配置。

完整工作流示例请参阅 `vignette("parallm")`。

## 许可证

MIT © Danniel Liu
