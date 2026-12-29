#!/usr/bin/env python3
"""Analyze ekg-agent debug JSON exports, benchmark run directories, or A/B runs."""

from __future__ import annotations

import argparse
import collections
import json
import sys
from pathlib import Path
from typing import Any


READ_ONLY_TOOLS = {
    "get_notes_with_all_tags",
    "get_notes_with_any_tags",
    "get_note_by_id",
    "search_notes",
    "list_all_tags",
    "read_agents_md",
    "read_file",
    "list_buffers",
    "read_buffer",
    "list_org_items",
    "emacs_help_search",
    "emacs_help_symbol",
    "emacs_info_search",
    "emacs_info_node",
    "web_browse",
    "web_search",
}

STATE_CHANGING_TOOLS = {
    "append_to_note",
    "replace_note",
    "create_note",
    "run_elisp",
    "run_code_tool",
    "run_subagent",
    "edit_file",
    "write_file",
    "edit_buffer",
    "run_interactive_command",
    "run_command",
    "append_to_current_note",
    "replace_current_note",
    "add_org_item",
    "set_org_item_status",
}

FILE_CHANGE_TOOLS = {"write_file", "edit_file", "edit_buffer"}

LOG_ERROR_MARKERS = [
    "LLM error",
    "Error starting LLM request",
    "Error in callback",
    "Completion blocked",
    "Timeout reached",
    "Max iterations",
    "force-cancelled",
]


def as_text(value: object) -> str:
    if value is None:
        return ""
    if isinstance(value, str):
        return value
    return json.dumps(value, sort_keys=True, ensure_ascii=False)


def char_count(value: object) -> int:
    if isinstance(value, str):
        return len(value)
    if isinstance(value, dict):
        return sum(char_count(item) for item in value.values())
    if isinstance(value, list):
        return sum(char_count(item) for item in value)
    return len(as_text(value))


def signature(name: str, args: object) -> str:
    return json.dumps([name, args], sort_keys=True, ensure_ascii=False)


def collect_interactions(data: dict[str, Any]) -> list[dict[str, Any]]:
    return data.get("prompt", {}).get("interactions", []) or []


def collect_tool_uses(interactions: list[dict[str, Any]]) -> list[dict[str, Any]]:
    uses: list[dict[str, Any]] = []
    for interaction in interactions:
        for use in interaction.get("tool_uses", []) or []:
            if isinstance(use, dict):
                item = dict(use)
                item["interaction_index"] = interaction.get("index")
                uses.append(item)
    return uses


def collect_tool_results(interactions: list[dict[str, Any]]) -> list[dict[str, Any]]:
    results: list[dict[str, Any]] = []
    for interaction in interactions:
        for result in interaction.get("tool_results", []) or []:
            if isinstance(result, dict):
                item = dict(result)
                item["interaction_index"] = interaction.get("index")
                results.append(item)
    return results


def history_entry_ok(entry: dict[str, Any]) -> bool:
    if "ok" in entry:
        return bool(entry["ok"])
    return not as_text(entry.get("result")).lstrip().startswith("Error:")


def finding(
    findings: list[tuple[str, str, str]], severity: str, title: str, detail: str
) -> None:
    findings.append((severity, title, detail))


def extract_findings(data: dict[str, Any]) -> tuple[list[tuple[str, str, str]], dict[str, Any]]:
    """Run deterministic checks on a debug session dict.

    Returns (findings, computed_stats).
    """
    findings: list[tuple[str, str, str]] = []
    prompt = data.get("prompt", {}) or {}
    session = data.get("session", {}) or {}
    metrics = data.get("metrics", {}) or {}
    turns = data.get("turns", []) or []
    log_text = (data.get("log", {}) or {}).get("text", "") or ""
    interactions = collect_interactions(data)
    tool_uses = collect_tool_uses(interactions)
    tool_results = collect_tool_results(interactions)
    history = data.get("tool_call_history", []) or []
    tools = prompt.get("tools", []) or []
    requirements = set(session.get("completion_requirements", []) or [])

    tool_use_names = [use.get("name", "") for use in tool_uses]
    ok_history = [entry for entry in history if history_entry_ok(entry)]
    failed_history = [entry for entry in history if not history_entry_ok(entry)]
    ok_history_names = [entry.get("name", "") for entry in ok_history]
    successful_names = set(ok_history_names)

    if not tool_uses and not history:
        finding(
            findings,
            "high",
            "No tool calls were recorded in prompt interactions.",
            "The agent likely spent the session in plain text, failed before tool use, "
            "or the provider did not store tool-use turns in the prompt.",
        )

    plain_assistant = [
        item
        for item in interactions
        if item.get("role") == "assistant"
        and item.get("content_type") == "string"
        and as_text(item.get("content")).strip()
    ]
    plain_text_turns = metrics.get("plain_text_turns")
    plain_count = (
        plain_text_turns
        if isinstance(plain_text_turns, int) and plain_text_turns > 0
        else len(plain_assistant)
    )
    if plain_count:
        finding(
            findings,
            "medium",
            f"{plain_count} assistant text turn(s) did not call tools.",
            "These turns usually force an extra LLM round trip because ekg-agent "
            "must remind the model to call an end or action tool.",
        )

    error_results = [
        result
        for result in tool_results
        if as_text(result.get("result")).lstrip().startswith("Error:")
    ]
    if failed_history:
        names = collections.Counter(entry.get("name", "unknown") for entry in failed_history)
        detail = ", ".join(f"{name}: {count}" for name, count in names.most_common())
        finding(findings, "high", f"{len(failed_history)} tool error result(s).", detail)
    elif error_results:
        names = collections.Counter(
            result.get("tool_name", "unknown") for result in error_results
        )
        detail = ", ".join(f"{name}: {count}" for name, count in names.most_common())
        finding(findings, "high", f"{len(error_results)} tool error result(s).", detail)

    log_error_markers = [marker for marker in LOG_ERROR_MARKERS if marker in log_text]
    if log_error_markers:
        finding(
            findings,
            "high",
            "Agent log contains failure/control-flow markers.",
            ", ".join(log_error_markers),
        )

    context_mutations = metrics.get("context_mutations")
    if isinstance(context_mutations, int) and context_mutations > 0:
        finding(
            findings,
            "medium",
            f"System prompt context mutated {context_mutations} time(s) mid-session.",
            "Mid-session changes to the prompt context invalidate LLM prompt caches.",
        )

    duplicate_counts = collections.Counter(
        signature(entry.get("name", ""), entry.get("args"))
        for entry in ok_history
        if entry.get("name", "") in READ_ONLY_TOOLS
    )
    duplicates = [sig for sig, count in duplicate_counts.items() if count > 1]
    if duplicates:
        examples = []
        for sig in duplicates[:5]:
            name, args = json.loads(sig)
            examples.append(f"{name}({as_text(args)[:120]}) x{duplicate_counts[sig]}")
        finding(
            findings,
            "medium",
            f"{len(duplicates)} repeated successful tool signature(s).",
            "; ".join(examples),
        )

    consecutive = []
    previous = None
    for name in tool_use_names:
        if name and name == previous:
            consecutive.append(name)
        previous = name
    if consecutive:
        counts = collections.Counter(consecutive)
        detail = ", ".join(f"{name}: {count}" for name, count in counts.most_common())
        finding(findings, "medium", "Consecutive repeated tool choices.", detail)

    repeated_status = sum(
        1
        for a, b in zip(tool_use_names, tool_use_names[1:])
        if a == b == "summarize_state"
    )
    if repeated_status:
        finding(
            findings,
            "medium",
            "Repeated summarize_state calls.",
            "The status reminder or blocker may be encouraging status loops.",
        )

    reminder_count = sum(
        1
        for item in interactions
        if item.get("role") == "user"
        and "Before doing more work, call `summarize_state`" in as_text(item.get("content"))
    )
    if reminder_count > 1:
        finding(
            findings,
            "medium",
            f"{reminder_count} status reminder prompt(s) were injected.",
            "The agent may be taking too long between meaningful progress updates.",
        )

    long_results = [
        result
        for result in tool_results
        if (result.get("result_char_count") or char_count(result.get("result"))) > 10000
    ]
    if long_results:
        names = collections.Counter(
            result.get("tool_name", "unknown") for result in long_results
        )
        detail = ", ".join(f"{name}: {count}" for name, count in names.most_common())
        finding(
            findings,
            "medium",
            f"{len(long_results)} large tool result(s) over 10k characters.",
            detail,
        )

    slow_tools = [
        entry
        for entry in history
        if isinstance(entry.get("duration_seconds"), (int, float))
        and entry["duration_seconds"] >= 15.0
    ]
    if slow_tools:
        detail = ", ".join(
            f"{e.get('name', 'unknown')} ({e['duration_seconds']:.1f}s)"
            for e in slow_tools[:5]
        )
        finding(
            findings,
            "low",
            f"{len(slow_tools)} slow tool call(s) >= 15s.",
            detail,
        )

    total_prompt_chars = char_count(prompt.get("context")) + char_count(interactions)
    peak_prompt_chars = metrics.get("peak_prompt_chars") or total_prompt_chars
    if peak_prompt_chars > 80000:
        finding(
            findings,
            "medium",
            f"Prompt transcript is large ({peak_prompt_chars:,} estimated characters).",
            "Consider tighter tool outputs, narrower reads, or summarizing older state.",
        )

    if "file-change" in requirements and not (successful_names & FILE_CHANGE_TOOLS):
        finding(
            findings,
            "high",
            "Required file change was not completed.",
            "completion_requirements contains file-change, but no edit/write tool "
            "is present in successful tool history.",
        )

    if "create-note" in requirements and "create_note" not in successful_names:
        finding(
            findings,
            "high",
            "Required note was not created.",
            "completion_requirements contains create-note, but create_note is absent "
            "from successful tool history.",
        )

    if "run-elisp" in requirements and "run_elisp" not in successful_names:
        finding(
            findings,
            "high",
            "Required run_elisp verification was not completed.",
            "completion_requirements contains run-elisp, but run_elisp is absent "
            "from successful tool history.",
        )

    if requirements and ok_history and not (successful_names & STATE_CHANGING_TOOLS):
        finding(
            findings,
            "medium",
            "No successful state-changing tools were recorded.",
            "The session did work, but all successful tool history entries were "
            "read-only or informational.",
        )

    read_before_write = 0
    saw_write = False
    for name in ok_history_names:
        if name in FILE_CHANGE_TOOLS:
            saw_write = True
        elif not saw_write and name in {"read_file", "read_buffer", "run_elisp"}:
            read_before_write += 1
    if "file-change" in requirements and read_before_write >= 4:
        finding(
            findings,
            "medium",
            "Long diagnosis/read loop before first edit.",
            f"{read_before_write} read/diagnostic calls occurred before any file edit.",
        )

    unused_tools = sorted(
        set(tool.get("name", "") for tool in tools if tool.get("name")) - set(tool_use_names)
    )
    if len(tools) >= 30 and len(unused_tools) / max(len(tools), 1) > 0.85:
        finding(
            findings,
            "low",
            "Large mostly-unused tool surface.",
            f"{len(tools)} tools were available; {len(unused_tools)} were unused.",
        )

    stats = {
        "interactions": interactions,
        "tool_uses": tool_uses,
        "tool_results": tool_results,
        "history": history,
        "ok_history": ok_history,
        "failed_history": failed_history,
        "error_results": error_results,
        "turns": turns,
        "metrics": metrics,
        "total_prompt_chars": total_prompt_chars,
        "peak_prompt_chars": peak_prompt_chars,
    }
    return findings, stats


def fmt_int(val: Any) -> str:
    if isinstance(val, (int, float)) and not isinstance(val, bool):
        return f"{int(val):,}"
    return "n/a"


def fmt_float(val: Any, suffix: str = "") -> str:
    if isinstance(val, (int, float)) and not isinstance(val, bool):
        return f"{float(val):.2f}{suffix}"
    return "n/a"


def analyze_session(data: dict[str, Any]) -> str:
    findings, stats = extract_findings(data)
    session = data.get("session", {}) or {}
    metrics = stats["metrics"]
    interactions = stats["interactions"]
    tool_uses = stats["tool_uses"]
    tool_results = stats["tool_results"]
    history = stats["history"]
    ok_history = stats["ok_history"]
    failed_history = stats["failed_history"]
    error_results = stats["error_results"]

    tool_use_names = [use.get("name", "") for use in tool_uses]
    tool_counter = collections.Counter(tool_use_names)
    result_counter = collections.Counter(
        result.get("tool_name", "unknown") for result in tool_results
    )
    durations_by_tool: dict[str, list[float]] = collections.defaultdict(list)
    errors_by_tool: collections.Counter[str] = collections.Counter()
    for entry in history:
        name = entry.get("name", "unknown")
        dur = entry.get("duration_seconds")
        if isinstance(dur, (int, float)):
            durations_by_tool[name].append(float(dur))
        if not history_entry_ok(entry):
            errors_by_tool[name] += 1
    if not failed_history:
        for result in error_results:
            errors_by_tool[result.get("tool_name", "unknown")] += 1

    lines = [
        "# EKG Agent Debug Analysis",
        "",
        f"- Schema: {data.get('schema')} v{data.get('schema_version')}",
        f"- Generated: {data.get('generated_at')}",
        f"- Session buffer: {session.get('buffer_name')}",
        f"- Interactions: {len(interactions)}",
        f"- Tool uses: {len(tool_uses)}",
        f"- Tool results: {len(tool_results)}",
        f"- Tool history entries: {len(history)} ({len(ok_history)} ok, {len(failed_history)} failed)",
        f"- Estimated prompt characters: {stats['total_prompt_chars']:,}",
    ]

    if metrics:
        lines.extend(
            [
                "",
                "## Telemetry Metrics",
                "",
                f"- LLM turns: {fmt_int(metrics.get('turn_count'))}",
                f"- Tokens: {fmt_int(metrics.get('total_tokens'))} "
                f"(in: {fmt_int(metrics.get('total_input_tokens'))}, "
                f"out: {fmt_int(metrics.get('total_output_tokens'))})",
                f"- LLM latency: {fmt_float(metrics.get('total_llm_latency_seconds'), 's')}",
                f"- Tool duration: {fmt_float(metrics.get('total_tool_duration_seconds'), 's')}",
                f"- Wall time: {fmt_float(metrics.get('wall_time_seconds'), 's')}",
                f"- Peak prompt chars: {fmt_int(metrics.get('peak_prompt_chars'))}",
                f"- Context mutations (cache invalidations): {fmt_int(metrics.get('context_mutations'))}",
                f"- Plain-text turns: {fmt_int(metrics.get('plain_text_turns'))}",
            ]
        )

    lines.extend(["", "## Findings", ""])
    severity_order = {"high": 0, "medium": 1, "low": 2}
    findings.sort(key=lambda item: (severity_order.get(item[0], 99), item[1]))
    if findings:
        for severity, title, detail in findings:
            lines.append(f"- **{severity.upper()}** {title} {detail}")
    else:
        lines.append("- No obvious deterministic inefficiencies found.")

    lines.extend(["", "## Tool Use Counts", ""])
    all_tool_names = set(tool_counter) | set(
        entry.get("name", "") for entry in history if entry.get("name")
    )
    if all_tool_names:
        ordered = sorted(
            all_tool_names,
            key=lambda n: (-tool_counter.get(n, 0), n),
        )
        for name in ordered:
            count = tool_counter.get(name, 0)
            result_count = result_counter.get(name, 0)
            errors = errors_by_tool.get(name, 0)
            durs = durations_by_tool.get(name)
            dur_str = ""
            if durs:
                avg_d = sum(durs) / len(durs)
                dur_str = f", avg {avg_d:.2f}s (total {sum(durs):.2f}s)"
            lines.append(
                f"- `{name}`: {count} use(s), {result_count} result(s), {errors} error(s){dur_str}"
            )
    else:
        lines.append("- No tool uses found.")

    lines.extend(["", "## Recommendation Prompts", ""])
    lines.append(
        "- For high-severity failures, inspect the exact interaction indexes and log text before editing code."
    )
    lines.append(
        "- Prefer improving existing tool descriptions, argument schemas, result limits, or guardrails before adding new tools."
    )
    lines.append(
        "- Add a new tool only when repeated failures show the model lacks a single safe operation it cannot compose from existing tools."
    )
    lines.append(
        "- Remove or hide tools when they are consistently unused or lure the model into the wrong workflow for this task type."
    )

    return "\n".join(lines) + "\n"


def resolve_summary_path(target: Path) -> Path:
    if target.is_dir():
        return target / "summary.json"
    return target


def load_summary(target: Path) -> tuple[dict[str, Any], Path]:
    summary_path = resolve_summary_path(target)
    with summary_path.open("r", encoding="utf-8") as handle:
        data = json.load(handle)
    return data, summary_path.parent


def fmt_pass_rate(passed: int, total: int) -> str:
    if total <= 0:
        return "-"
    pct = 100.0 * passed / total
    return f"{passed}/{total} ({pct:.0f}%)"


def fmt_check_cell(val: Any) -> str:
    if val == "skip" or val is None:
        return "-"
    return "PASS" if val else "FAIL"


def task_tokens(task: dict[str, Any]) -> int | None:
    inp = task.get("input_tokens")
    out = task.get("output_tokens")
    if inp is None and out is None:
        return None
    return int(inp or 0) + int(out or 0)


def analyze_run_dir(target: Path) -> str:
    summary, run_dir = load_summary(target)
    totals = summary.get("totals", {}) or {}
    tasks = summary.get("tasks", []) or []

    dirty_suffix = " (dirty)" if summary.get("git_dirty") else ""
    lines = [
        "# EKG Agent Benchmark Run Summary",
        "",
        f"- Run directory: `{run_dir}`",
        f"- Generated: {summary.get('generated_at')}",
        f"- Git commit: `{summary.get('git_commit') or 'unknown'}`{dirty_suffix}",
        f"- Provider: `{summary.get('provider')}`",
        f"- Split filter: `{summary.get('split_filter', 'all')}`",
        "",
        "## Aggregate Metrics by Split",
        "",
        "| Split | Tasks | Task Pass | Skill Pass | Mem Pass | Avg Iters | Wall Time | Tokens | Peak Chars | Tool Errs | Ctx Mut | Interf | Max Stall |",
        "| --- | ---: | --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |",
    ]

    for key, label in [("overall", "Overall"), ("held_in", "Held-In"), ("held_out", "Held-Out")]:
        sub = totals.get(key) or {}
        if key != "overall" and not sub.get("count"):
            continue
        lines.append(
            f"| {label} | {sub.get('count', 0)} "
            f"| {fmt_pass_rate(sub.get('task_pass', 0), sub.get('task_total', 0))} "
            f"| {fmt_pass_rate(sub.get('skill_pass', 0), sub.get('skill_total', 0))} "
            f"| {fmt_pass_rate(sub.get('memory_pass', 0), sub.get('memory_total', 0))} "
            f"| {fmt_float(sub.get('avg_iterations'))} "
            f"| {fmt_float(sub.get('total_wall_time'), 's')} "
            f"| {fmt_int(sub.get('total_tokens'))} "
            f"| {fmt_int(sub.get('peak_prompt_chars'))} "
            f"| {fmt_int(sub.get('total_tool_errors'))} "
            f"| {fmt_int(sub.get('total_context_mutations'))} "
            f"| {fmt_int(sub.get('interference_task_count'))} "
            f"| {fmt_int(sub.get('max_stall_ms'))}ms |"
        )

    lines.extend(
        [
            "",
            "## Task Results",
            "",
            "| Task | Split | Status | Task | Skill | Mem | Iters | Tokens | Wall | Errs | Interf | Stall |",
            "| --- | --- | --- | --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |",
        ]
    )

    finding_clusters: collections.Counter[tuple[str, str]] = collections.Counter()
    failing_tasks: list[dict[str, Any]] = []
    interfering_tasks: list[dict[str, Any]] = []

    for task in tasks:
        tok = task_tokens(task)
        interf = task.get("interference_issues") or []
        lines.append(
            f"| {task.get('name')} | {task.get('split', 'held-in')} "
            f"| {task.get('status')} "
            f"| {fmt_check_cell(task.get('task_passed'))} "
            f"| {fmt_check_cell(task.get('skill_passed'))} "
            f"| {fmt_check_cell(task.get('memory_passed'))} "
            f"| {fmt_int(task.get('iterations'))} "
            f"| {fmt_int(tok)} "
            f"| {fmt_float(task.get('wall_time'), 's')} "
            f"| {fmt_int(task.get('tool_error_count'))} "
            f"| {len(interf)} "
            f"| {fmt_int(task.get('max_stall_ms'))}ms |"
        )
        if any(
            task.get(k) is False for k in ("task_passed", "skill_passed", "memory_passed")
        ) or task.get("status") not in ("done", "unknown"):
            failing_tasks.append(task)
        if interf:
            interfering_tasks.append(task)

        debug_rel = task.get("debug_json")
        if debug_rel:
            debug_path = run_dir / debug_rel
            if debug_path.is_file():
                try:
                    with debug_path.open("r", encoding="utf-8") as handle:
                        session_data = json.load(handle)
                    task_findings, _ = extract_findings(session_data)
                    for sev, title, _ in task_findings:
                        finding_clusters[(sev, title)] += 1
                except (OSError, json.JSONDecodeError):
                    pass

    if failing_tasks:
        lines.extend(["", "## Failing / Non-Completed Tasks", ""])
        for task in failing_tasks:
            err = task.get("error_message")
            suffix = f" — {err}" if err else ""
            lines.append(
                f"- `{task.get('name')}` [{task.get('split', 'held-in')}] "
                f"status={task.get('status')} "
                f"task={fmt_check_cell(task.get('task_passed'))} "
                f"skill={fmt_check_cell(task.get('skill_passed'))} "
                f"mem={fmt_check_cell(task.get('memory_passed'))}{suffix}"
            )

    if interfering_tasks:
        lines.extend(["", "## Non-Interference Issues", ""])
        for task in interfering_tasks:
            issues = "; ".join(task.get("interference_issues") or [])
            lines.append(f"- `{task.get('name')}`: {issues}")

    if finding_clusters:
        lines.extend(["", "## Top Recurring Debug Findings", ""])
        severity_order = {"high": 0, "medium": 1, "low": 2}
        ranked = sorted(
            finding_clusters.items(),
            key=lambda kv: (-kv[1], severity_order.get(kv[0][0], 99), kv[0][1]),
        )
        for (sev, title), count in ranked[:12]:
            lines.append(f"- **{sev.upper()}** ({count} task(s)): {title}")

    return "\n".join(lines) + "\n"


def fmt_delta_num(
    base: Any, cand: Any, suffix: str = "", integer: bool = False, lower_is_better: bool = False
) -> str:
    if not isinstance(base, (int, float)) or not isinstance(cand, (int, float)):
        return "n/a"
    if isinstance(base, bool) or isinstance(cand, bool):
        return "n/a"
    diff = cand - base
    if integer:
        diff_str = f"{int(diff):+,}{suffix}"
    else:
        diff_str = f"{diff:+.2f}{suffix}"
    pct_str = ""
    if base != 0:
        pct = 100.0 * diff / base
        pct_str = f" ({pct:+.1f}%)"
    marker = ""
    if diff != 0:
        improved = (diff < 0) if lower_is_better else (diff > 0)
        marker = " +" if improved else " !"
    return f"{diff_str}{pct_str}{marker}".strip()


def fmt_delta_rate(bp: int, bt: int, cp: int, ct: int) -> str:
    if bt <= 0 or ct <= 0:
        return "n/a"
    br = 100.0 * bp / bt
    cr = 100.0 * cp / ct
    diff = cr - br
    return f"{diff:+.1f}pp"


def compare_runs(baseline_target: Path, candidate_target: Path) -> tuple[str, list[str], list[str]]:
    """Compare two benchmark runs.

    Returns (markdown_report, held_out_regressions, all_regressions).
    """
    base_sum, base_dir = load_summary(baseline_target)
    cand_sum, cand_dir = load_summary(candidate_target)

    base_totals = base_sum.get("totals", {}) or {}
    cand_totals = cand_sum.get("totals", {}) or {}

    lines = [
        "# EKG Agent Benchmark A/B Comparison",
        "",
        f"- **Baseline:** `{base_dir}` "
        f"(commit `{base_sum.get('git_commit') or 'unknown'}`, "
        f"provider `{base_sum.get('provider')}`, "
        f"{base_sum.get('generated_at')})",
        f"- **Candidate:** `{cand_dir}` "
        f"(commit `{cand_sum.get('git_commit') or 'unknown'}`, "
        f"provider `{cand_sum.get('provider')}`, "
        f"{cand_sum.get('generated_at')})",
    ]

    for key, label in [("overall", "Overall"), ("held_in", "Held-In"), ("held_out", "Held-Out")]:
        b = base_totals.get(key) or {}
        c = cand_totals.get(key) or {}
        if key != "overall" and not b.get("count") and not c.get("count"):
            continue
        lines.extend(
            [
                "",
                f"## {label} Metrics",
                "",
                "| Metric | Baseline | Candidate | Delta |",
                "| --- | ---: | ---: | ---: |",
                f"| Task pass rate | {fmt_pass_rate(b.get('task_pass', 0), b.get('task_total', 0))} "
                f"| {fmt_pass_rate(c.get('task_pass', 0), c.get('task_total', 0))} "
                f"| {fmt_delta_rate(b.get('task_pass', 0), b.get('task_total', 0), c.get('task_pass', 0), c.get('task_total', 0))} |",
                f"| Skill pass rate | {fmt_pass_rate(b.get('skill_pass', 0), b.get('skill_total', 0))} "
                f"| {fmt_pass_rate(c.get('skill_pass', 0), c.get('skill_total', 0))} "
                f"| {fmt_delta_rate(b.get('skill_pass', 0), b.get('skill_total', 0), c.get('skill_pass', 0), c.get('skill_total', 0))} |",
                f"| Memory pass rate | {fmt_pass_rate(b.get('memory_pass', 0), b.get('memory_total', 0))} "
                f"| {fmt_pass_rate(c.get('memory_pass', 0), c.get('memory_total', 0))} "
                f"| {fmt_delta_rate(b.get('memory_pass', 0), b.get('memory_total', 0), c.get('memory_pass', 0), c.get('memory_total', 0))} |",
                f"| Avg iterations | {fmt_float(b.get('avg_iterations'))} "
                f"| {fmt_float(c.get('avg_iterations'))} "
                f"| {fmt_delta_num(b.get('avg_iterations'), c.get('avg_iterations'), lower_is_better=True)} |",
                f"| Total wall time | {fmt_float(b.get('total_wall_time'), 's')} "
                f"| {fmt_float(c.get('total_wall_time'), 's')} "
                f"| {fmt_delta_num(b.get('total_wall_time'), c.get('total_wall_time'), 's', lower_is_better=True)} |",
                f"| Total tokens | {fmt_int(b.get('total_tokens'))} "
                f"| {fmt_int(c.get('total_tokens'))} "
                f"| {fmt_delta_num(b.get('total_tokens'), c.get('total_tokens'), integer=True, lower_is_better=True)} |",
                f"| Input tokens | {fmt_int(b.get('total_input_tokens'))} "
                f"| {fmt_int(c.get('total_input_tokens'))} "
                f"| {fmt_delta_num(b.get('total_input_tokens'), c.get('total_input_tokens'), integer=True, lower_is_better=True)} |",
                f"| Output tokens | {fmt_int(b.get('total_output_tokens'))} "
                f"| {fmt_int(c.get('total_output_tokens'))} "
                f"| {fmt_delta_num(b.get('total_output_tokens'), c.get('total_output_tokens'), integer=True, lower_is_better=True)} |",
                f"| Peak prompt chars | {fmt_int(b.get('peak_prompt_chars'))} "
                f"| {fmt_int(c.get('peak_prompt_chars'))} "
                f"| {fmt_delta_num(b.get('peak_prompt_chars'), c.get('peak_prompt_chars'), integer=True, lower_is_better=True)} |",
                f"| Total tool errors | {fmt_int(b.get('total_tool_errors'))} "
                f"| {fmt_int(c.get('total_tool_errors'))} "
                f"| {fmt_delta_num(b.get('total_tool_errors'), c.get('total_tool_errors'), integer=True, lower_is_better=True)} |",
                f"| Context mutations | {fmt_int(b.get('total_context_mutations'))} "
                f"| {fmt_int(c.get('total_context_mutations'))} "
                f"| {fmt_delta_num(b.get('total_context_mutations'), c.get('total_context_mutations'), integer=True, lower_is_better=True)} |",
                f"| Interference tasks | {fmt_int(b.get('interference_task_count'))} "
                f"| {fmt_int(c.get('interference_task_count'))} "
                f"| {fmt_delta_num(b.get('interference_task_count'), c.get('interference_task_count'), integer=True, lower_is_better=True)} |",
                f"| Max stall | {fmt_int(b.get('max_stall_ms'))}ms "
                f"| {fmt_int(c.get('max_stall_ms'))}ms "
                f"| {fmt_delta_num(b.get('max_stall_ms'), c.get('max_stall_ms'), 'ms', integer=True, lower_is_better=True)} |",
            ]
        )

    base_tasks = {t.get("name"): t for t in (base_sum.get("tasks") or []) if t.get("name")}
    cand_tasks = {t.get("name"): t for t in (cand_sum.get("tasks") or []) if t.get("name")}
    common_names = sorted(set(base_tasks) & set(cand_tasks))
    only_base = sorted(set(base_tasks) - set(cand_tasks))
    only_cand = sorted(set(cand_tasks) - set(base_tasks))

    regressions: list[str] = []
    held_out_regressions: list[str] = []
    improvements: list[str] = []
    still_failing: list[str] = []
    token_shifts: list[tuple[int, str, int, int]] = []

    for name in common_names:
        bt = base_tasks[name]
        ct = cand_tasks[name]
        split = ct.get("split") or bt.get("split") or "held-in"
        tag = f"[{split.upper()}]"

        reg_reasons: list[str] = []
        imp_reasons: list[str] = []
        fail_checks: list[str] = []

        for key, label in [
            ("task_passed", "task"),
            ("skill_passed", "skill"),
            ("memory_passed", "memory"),
        ]:
            bv = bt.get(key)
            cv = ct.get(key)
            if bv is True and cv is False:
                reg_reasons.append(f"{label}: PASS -> FAIL")
            elif bv is False and cv is True:
                imp_reasons.append(f"{label}: FAIL -> PASS")
            elif bv is False and cv is False:
                fail_checks.append(label)

        bi = bt.get("interference_issues") or []
        ci = ct.get("interference_issues") or []
        if not bi and ci:
            reg_reasons.append(f"new interference: {'; '.join(ci)}")
        elif bi and not ci:
            imp_reasons.append("cleared interference")

        if reg_reasons:
            entry = f"`{name}` {tag}: {', '.join(reg_reasons)}"
            regressions.append(entry)
            if split == "held-out":
                held_out_regressions.append(entry)
        if imp_reasons:
            improvements.append(f"`{name}` {tag}: {', '.join(imp_reasons)}")
        if fail_checks and not reg_reasons:
            still_failing.append(f"`{name}` {tag}: failing {', '.join(fail_checks)}")

        btok = task_tokens(bt)
        ctok = task_tokens(ct)
        if btok is not None and ctok is not None and btok != ctok:
            token_shifts.append((ctok - btok, name, btok, ctok))

    lines.extend(["", "## Task Diffs", ""])
    lines.append(f"### Regressions ({len(regressions)})")
    if regressions:
        for item in regressions:
            lines.append(f"- {item}")
    else:
        lines.append("- None.")

    lines.extend(["", f"### Improvements ({len(improvements)})"])
    if improvements:
        for item in improvements:
            lines.append(f"- {item}")
    else:
        lines.append("- None.")

    if still_failing:
        lines.extend(["", f"### Still Failing ({len(still_failing)})"])
        for item in still_failing:
            lines.append(f"- {item}")

    if token_shifts:
        token_shifts.sort(key=lambda item: -abs(item[0]))
        lines.extend(["", "### Largest Token Deltas", ""])
        for diff, name, btok, ctok in token_shifts[:8]:
            pct = f" ({100.0 * diff / btok:+.1f}%)" if btok > 0 else ""
            lines.append(f"- `{name}`: {btok:,} -> {ctok:,} ({diff:+,}{pct})")

    if only_base or only_cand:
        lines.extend(["", "### Unmatched Tasks", ""])
        if only_base:
            lines.append(f"- Only in baseline: {', '.join(only_base)}")
        if only_cand:
            lines.append(f"- Only in candidate: {', '.join(only_cand)}")

    return "\n".join(lines) + "\n", held_out_regressions, regressions


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Analyze ekg-agent debug JSON exports, benchmark run directories, or A/B runs."
    )
    parser.add_argument(
        "target",
        nargs="?",
        help="Path to a debug session JSON file, a summary.json file, or a benchmark run directory.",
    )
    parser.add_argument(
        "--compare",
        nargs=2,
        metavar=("BASELINE", "CANDIDATE"),
        help="Compare two benchmark run directories (or summary.json files).",
    )
    parser.add_argument(
        "--fail-on-regression",
        action="store_true",
        help="With --compare, exit with code 1 if any held-out task regressed "
        "(or any task regressed if no held-out tasks are present).",
    )
    return parser


def main(argv: list[str]) -> int:
    parser = build_parser()
    args = parser.parse_args(argv[1:])

    if args.compare:
        base_path, cand_path = Path(args.compare[0]), Path(args.compare[1])
        report, held_out_regs, all_regs = compare_runs(base_path, cand_path)
        print(report, end="")
        if args.fail_on_regression:
            base_sum, _ = load_summary(base_path)
            cand_sum, _ = load_summary(cand_path)
            has_held_out = bool(
                (base_sum.get("totals", {}).get("held_out", {}) or {}).get("count")
                or (cand_sum.get("totals", {}).get("held_out", {}) or {}).get("count")
            )
            failing = held_out_regs if has_held_out else all_regs
            if failing:
                scope = "held-out" if has_held_out else "overall"
                print(
                    f"\nRegression gate failed: {len(failing)} {scope} regression(s) detected.",
                    file=sys.stderr,
                )
                return 1
        return 0

    if not args.target:
        parser.print_usage(sys.stderr)
        return 2

    target = Path(args.target)
    if target.is_dir():
        print(analyze_run_dir(target), end="")
        return 0

    with target.open("r", encoding="utf-8") as handle:
        data = json.load(handle)

    if data.get("schema") == "ekg-agent-bench-summary":
        print(analyze_run_dir(target), end="")
    else:
        print(analyze_session(data), end="")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
