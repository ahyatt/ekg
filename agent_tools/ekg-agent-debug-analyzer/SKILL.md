---
name: ekg-agent-debug-analyzer
description: Analyze EKG agent debug JSON exports produced by `ekg-agent-export-debug-json` and benchmark run directories produced by `ekg-agent-bench`; use when investigating slow, looping, failed, or inefficient ekg-agent sessions, comparing A/B harness changes, and deciding whether to improve prompts, tool descriptions, tool schemas, result truncation, guardrails, or add/remove ekg-agent tools.
---

# EKG Agent Debug Analyzer

Use this skill to turn `ekg-agent-export-debug-json` files and `ekg-agent-bench`
run directories into concrete agent improvements. The goal is not just to
summarize a session; identify where the agent wasted turns or tokens, failed,
chose the wrong tool, invalidated its prompt cache, received bad tool output,
interfered with Emacs, or lacked the right tool affordance, then make the
smallest effective change and verify with an A/B run.

## Workflow

1. Run the bundled analyzer in one of three modes:

   Single-session debug export:
   ```sh
   python3 agent_tools/ekg-agent-debug-analyzer/scripts/analyze_debug_json.py /tmp/ekg-agent-debug-....json
   ```

   Benchmark run directory (summarizes `summary.json` and clusters findings across exported task JSONs):
   ```sh
   python3 agent_tools/ekg-agent-debug-analyzer/scripts/analyze_debug_json.py /path/to/bench-results/run-YYYYMMDD-HHMMSS
   ```

   A/B comparison between baseline and candidate benchmark runs:
   ```sh
   python3 agent_tools/ekg-agent-debug-analyzer/scripts/analyze_debug_json.py \
     --compare /path/to/baseline-run /path/to/candidate-run --fail-on-regression
   ```

2. Read the generated findings, then inspect the JSON directly for the cited
   interaction indexes, tool names, log markers, per-turn telemetry, and result sizes.

3. Classify each issue:
   - Prompt issue: the instructions or system context nudge the agent into the
     wrong behavior, or mutate mid-session (`metrics.context_mutations > 0`).
   - Tool description/schema issue: the correct tool exists, but the model does
     not know when or how to call it.
   - Tool output issue: a tool returns too much text, too little structure, or
     errors that are hard to recover from.
   - Missing tool issue: the agent repeatedly tries to compose an operation that
     should be one safe, explicit tool.
   - Bad tool issue: a tool is consistently unused, dangerous for the workflow,
     or attracts wrong calls.
   - Non-interference issue: a tool or hook calls `pop-to-buffer`, `read-string`,
     clobbers `*Help*`/`*Apropos*`/`*info*`, stalls the Emacs main thread, or
     leaves orphan processes/pending questions.

4. Prefer changes in this order:
   - Tighten `ekg-agent-instructions-intro` or tool-level guidance.
   - Improve existing `make-llm-tool` descriptions and argument metadata.
   - Add result limits, paging, summaries, or structured return data to noisy
     tools.
   - Add a new tool only when the transcript shows repeated failed composition.
   - Remove or hide tools only when evidence shows they hurt the task class.

5. When editing EKG itself, update focused tests in `ekg-agent-test.el` (or
   `ekg-agent-bench-test.el`). Run:

   ```sh
   eldev test ekg-agent-test.el
   eldev test ekg-agent-bench-test.el
   eldev compile
   eldev lint ekg-agent.el ekg-agent-bench.el
   ```

## JSON Fields

Important fields in a session export (`schema: "ekg-agent-debug-session"`):

- `metrics`: aggregate Flight Recorder telemetry — `turn_count`,
  `total_input_tokens`, `total_output_tokens`, `total_tokens`,
  `total_llm_latency_seconds`, `peak_prompt_chars`, `final_prompt_chars`,
  `context_mutations`, `plain_text_turns`, `total_tool_calls`,
  `successful_tool_calls`, `failed_tool_calls`, `total_tool_duration_seconds`,
  and `wall_time_seconds`.
- `turns`: chronological per-LLM-turn records with `iteration`,
  `latency_seconds`, `input_tokens`, `output_tokens`, `context_chars`,
  `context_hash`, `prompt_chars`, `tool_count`, `has_text`, and `status`.
- `prompt.interactions`: the conversation in prompt order. Each item has
  `role`, `content_type`, `content`, `tool_uses`, `tool_results`, and
  `multi_turn_plist`.
- `prompt.tools`: the tool surface available to the model, including names,
  descriptions, args, and async flags.
- `tool_call_history`: all tool executions (both successful and failed) in
  chronological order, with `name`, `args`, `result`, `result_char_count`,
  `ok`, `duration_seconds`, `time`, and `time_iso`.
- `configuration`: relevant limits (`timeout_seconds`, `max_iterations`,
  `llm_max_tokens`, truncation caps) and retry/status settings.
- `log.text`: user-visible log lines, including timeout, max-iterations,
  cancellation, and LLM error markers.

Important fields in a benchmark run summary (`schema: "ekg-agent-bench-summary"`):

- `totals.overall`, `totals.held_in`, `totals.held_out`: pass rates, average
  iterations, wall time, tokens, peak prompt chars, tool errors, context
  mutations, interference task count, and max main-thread stall (ms).
- `tasks`: per-task results including `split`, `status`, pass booleans,
  telemetry counters, `interference_issues`, and relative `debug_json` path.

## Report Format

When reporting back, lead with findings ordered by severity. For each finding,
include the evidence path, such as `prompt.interactions[7].tool_results[0]` or
`turns[3]`, the tool name, and the observed consequence. Then list proposed
code or tool changes and the tests that cover them.
