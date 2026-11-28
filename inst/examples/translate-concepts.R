# ---------------------------------------------------------------------------
# Example: translate and explain concepts in batches (formerly a 227-line
# copy-pasted script with hand-written httr2 plumbing and RData checkpoints).
#
# Requires: an API key you supply explicitly through `api_key`
# (the example reads it from the MY_LLM_KEY environment variable).
# ---------------------------------------------------------------------------

library(parallm)

# Find the key yourself and pass it explicitly; the package will not look at
# environment variables once `api_key` is supplied.
api_key <- Sys.getenv("MY_LLM_KEY")   # or api_key <- "sk-..."

concepts <- data.frame(
  name = c("PageRank", "BERT", "LoRA", "attention", "gradient descent",
           "diffusion model", "transformer"),
  pagerank = c(0.91, 0.88, 0.84, 0.80, 0.78, 0.71, 0.69),
  stringsAsFactors = FALSE
)

system_prompt <- paste(
  "You are an expert technical writer for LLM pre-training data.",
  "For each concept: translate the name into precise Chinese and write a",
  "detailed Chinese explanation (10-15 sentences) covering what it is, how it",
  "works, real-world use, and how it relates to neighbouring concepts.",
  "Return ONLY a JSON array, one object per input, no code fences.",
  'Format: [{"name": "...", "name_cn": "...", "explanation": "..."}]'
)

res <- llm_batch(
  concepts,
  # One request per chunk of 20 concepts, numbered like the original prompt.
  prompt = function(chunk) paste(
    sprintf("%d. %s (PageRank: %.6f)", seq_len(nrow(chunk)),
            chunk$name, chunk$pagerank),
    collapse = "\n"
  ),
  system = system_prompt,
  provider = "qwen",
  model = "qwen3.7-flash",
  api_key = api_key,
  temperature = 0.2,
  batch_size = 20,      # concepts per request
  max_active = 50,      # concurrent requests (actually honoured)
  pack_key = "name",    # match response items back to rows
  json = TRUE,
  extra_body = list(enable_thinking = FALSE),
  journal = "translate_journal.jsonl",   # resume by re-running
  progress = TRUE
)

print(res[, c("id", "text", "total_tokens", "error")])
cat("tokens:", attr(res, "usage_total")$total_tokens, "\n")

# Business output: one JSON object per row.
llm_write_jsonl(res[, c("id", "text", "json")], "concepts_translated.jsonl")

# Re-running the same call after an interruption makes zero HTTP requests for
# finished chunks; the journal is the source of truth.
