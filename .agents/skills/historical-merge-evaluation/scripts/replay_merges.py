#!/usr/bin/env python3
"""Replay Kinetic Merge against real-world historical 2-parent merge commits.

Two modes:
  scan   - Pure-git candidate discovery and tier prioritization (sandbox-safe).
  replay - Runs staged Kinetic Merge JARs on top candidates and compares against
           both historical ground truth ($sha) and standard `git merge-tree`.

Safety: `replay` runs `git merge --abort`, `git reset --hard`, and `git clean -fdxq`
on the target repository. It refuses to run against the active Kinetic Merge
workspace and requires the target clone to live under `/tmp` unless
`--allow-non-tmp` is explicitly passed.
"""

import argparse
import csv
import re
import subprocess
import sys
import tempfile
import time
from pathlib import Path
from typing import Dict, List, Optional, Set, Tuple

WORKSPACE_ROOT = Path(__file__).resolve().parents[4]
DEFAULT_STAGED_JARS = (
    WORKSPACE_ROOT / "git-cli-application" / "target" / "stagedJarsForJReleaser"
)

COLOR_CFG = [
    "-c", "color.diff.frag=normal",
    "-c", "color.diff.meta=normal",
    "-c", "color.diff.old=red",
    "-c", "color.diff.new=green",
    "-c", "color.diff.oldMoved=magenta",
    "-c", "color.diff.newMoved=cyan",
    "-c", "color.diff.oldMovedAlternative=magenta",
    "-c", "color.diff.newMovedAlternative=cyan",
]

TIER_RANK = {
    "A_two_sided_moves": 0,
    "B_git_conflict_with_moves": 1,
    "C_move_vs_edit": 2,
}

CANDIDATE_FIELDS = [
    "tier",
    "sha",
    "p1",
    "p2",
    "base",
    "num_bases",
    "total_changed_files",
    "overlap_files",
    "renames_p1",
    "renames_p2",
    "moved_p1",
    "moved_p2",
    "moved_overlap_p1",
    "moved_overlap_p2",
    "git_conflicted",
    "git_matches_truth",
    "git_tree_oid",
    "subject",
]

RESULT_FIELDS = [
    "tier",
    "sha",
    "p1",
    "p2",
    "base",
    "total_changed_files",
    "overlap_files",
    "moved_p1",
    "moved_p2",
    "renames_p1",
    "renames_p2",
    "git_conflicted",
    "git_matches_truth",
    "km_outcome",
    "km_exit_code",
    "elapsed_s",
    "files_merged",
    "files_merged_time",
    "post_align_time",
    "km_moves_total",
    "km_moves_single",
    "km_moves_divergent",
    "km_moves_ambiguous",
    "conflict_hunks",
    "convergence_hunks",
    "diff_files_vs_truth",
    "diff_files_vs_git",
    "error_summary",
    "subject",
]


def is_under(path: Path, parent: Path) -> bool:
    try:
        path.relative_to(parent)
        return True
    except ValueError:
        return False


def enforce_replay_safety(repo: Path, allow_non_tmp: bool) -> None:
    repo_resolved = repo.resolve()
    if repo_resolved == WORKSPACE_ROOT or is_under(repo_resolved, WORKSPACE_ROOT):
        print(
            f"ERROR: Refusing to run replay inside the active Kinetic Merge workspace "
            f"({repo_resolved}). Clone the repository into /tmp/km-eval-<name> instead.",
            file=sys.stderr,
        )
        sys.exit(2)

    if not allow_non_tmp:
        allowed_roots = {
            Path("/tmp").resolve(),
            Path("/private/tmp"),
            Path(tempfile.gettempdir()).resolve(),
        }
        if not any(is_under(repo_resolved, root) for root in allowed_roots):
            print(
                f"ERROR: Refusing to run replay outside /tmp ({repo_resolved}). "
                f"Clone into /tmp/km-eval-<name> (or pass --allow-non-tmp to override).",
                file=sys.stderr,
            )
            sys.exit(2)


def run_git(repo: Path, args: List[str], binary: bool = False) -> subprocess.CompletedProcess:
    return subprocess.run(
        ["git", "-C", str(repo), *args],
        capture_output=True,
        text=not binary,
        errors=None if binary else "replace",
    )


def changed_files(repo: Path, base: str, commit: str) -> Set[str]:
    res = run_git(repo, ["diff", "--no-ext-diff", "--no-renames", "--name-only", base, commit])
    if res.returncode != 0:
        return set()
    return {line for line in res.stdout.splitlines() if line}


def count_renames(repo: Path, base: str, commit: str) -> int:
    res = run_git(repo, ["diff", "--no-ext-diff", "--summary", "-M40%", base, commit])
    if res.returncode != 0:
        return 0
    return sum(
        1
        for line in res.stdout.splitlines()
        if line.startswith(" rename ") or line.startswith(" copy ")
    )


def count_moved_lines(repo: Path, base: str, commit: str, paths: Optional[List[str]] = None) -> int:
    args = [
        *COLOR_CFG,
        "diff",
        "--no-ext-diff",
        "--color=always",
        "--color-moved=blocks",
        "--color-moved-ws=ignore-all-space",
        base,
        commit,
    ]
    if paths is not None:
        args.append("--")
        args.extend(paths)
    res = run_git(repo, args, binary=True)
    if res.returncode != 0:
        return 0
    count = 0
    for line in res.stdout.splitlines():
        if b"\x1b[35m" in line or b"\x1b[36m" in line:
            count += 1
    return count


def check_git_merge_tree(repo: Path, sha: str, p1: str, p2: str) -> Tuple[bool, bool, str]:
    res = run_git(repo, ["merge-tree", "--write-tree", p1, p2])
    if res.returncode != 0:
        return True, False, ""
    lines = res.stdout.splitlines()
    tree_oid = lines[0].strip() if lines else ""
    truth_res = run_git(repo, ["rev-parse", f"{sha}^{{tree}}"])
    truth_tree = truth_res.stdout.strip() if truth_res.returncode == 0 else ""
    return False, (bool(tree_oid) and tree_oid == truth_tree), tree_oid


def cmd_scan(args: argparse.Namespace) -> None:
    repo = Path(args.repo)
    out_dir = Path(args.out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    out_csv = out_dir / f"{args.name}-candidates.csv"

    log_res = run_git(
        repo,
        [
            "log",
            "--merges",
            "--min-parents=2",
            "--max-parents=2",
            "--format=%H%x00%P%x00%s",
            "-n",
            str(args.limit),
        ],
    )
    if log_res.returncode != 0:
        print(f"git log failed: {log_res.stderr}", file=sys.stderr)
        sys.exit(1)

    lines = [l for l in log_res.stdout.splitlines() if l]
    stats = {
        "scanned": len(lines),
        "no_base": 0,
        "one_sided_empty": 0,
        "too_many_files": 0,
        "no_overlap": 0,
        "no_moves": 0,
        "A_two_sided_moves": 0,
        "B_git_conflict_with_moves": 0,
        "C_move_vs_edit": 0,
    }
    candidates: List[Dict] = []

    t0 = time.monotonic()
    for raw in lines:
        parts = raw.split("\x00", 2)
        if len(parts) < 2:
            continue
        sha = parts[0]
        parents = parts[1].split()
        subject = parts[2] if len(parts) > 2 else ""
        if len(parents) != 2:
            continue
        p1, p2 = parents

        mb_all = run_git(repo, ["merge-base", "--all", p1, p2])
        bases = [b.strip() for b in mb_all.stdout.splitlines() if b.strip()]
        if not bases:
            stats["no_base"] += 1
            continue
        # Match Kinetic Merge's `git merge-base ourBranchHead theirBranchHead`
        mb_one = run_git(repo, ["merge-base", p1, p2])
        base = mb_one.stdout.strip() or bases[0]

        files_p1 = changed_files(repo, base, p1)
        files_p2 = changed_files(repo, base, p2)
        if not files_p1 or not files_p2:
            stats["one_sided_empty"] += 1
            continue

        all_files = files_p1 | files_p2
        if len(all_files) > args.max_files:
            stats["too_many_files"] += 1
            continue

        overlap = sorted(files_p1 & files_p2)
        if not overlap:
            stats["no_overlap"] += 1
            continue

        renames_p1 = count_renames(repo, base, p1)
        renames_p2 = count_renames(repo, base, p2)
        moved_p1 = count_moved_lines(repo, base, p1)
        moved_p2 = count_moved_lines(repo, base, p2)

        if moved_p1 == 0 and moved_p2 == 0 and renames_p1 == 0 and renames_p2 == 0:
            stats["no_moves"] += 1
            continue

        moved_ov_p1 = count_moved_lines(repo, base, p1, overlap) if moved_p1 > 0 else 0
        moved_ov_p2 = count_moved_lines(repo, base, p2, overlap) if moved_p2 > 0 else 0

        git_conflicted, git_matches_truth, git_tree_oid = check_git_merge_tree(repo, sha, p1, p2)

        side1_moves = moved_p1 > 0 or renames_p1 > 0
        side2_moves = moved_p2 > 0 or renames_p2 > 0
        if side1_moves and side2_moves:
            tier = "A_two_sided_moves"
        elif git_conflicted:
            tier = "B_git_conflict_with_moves"
        else:
            tier = "C_move_vs_edit"

        stats[tier] += 1
        candidates.append(
            {
                "tier": tier,
                "sha": sha,
                "p1": p1,
                "p2": p2,
                "base": base,
                "num_bases": len(bases),
                "total_changed_files": len(all_files),
                "overlap_files": len(overlap),
                "renames_p1": renames_p1,
                "renames_p2": renames_p2,
                "moved_p1": moved_p1,
                "moved_p2": moved_p2,
                "moved_overlap_p1": moved_ov_p1,
                "moved_overlap_p2": moved_ov_p2,
                "git_conflicted": git_conflicted,
                "git_matches_truth": git_matches_truth,
                "git_tree_oid": git_tree_oid,
                "subject": subject[:160],
            }
        )

    candidates.sort(
        key=lambda c: (
            TIER_RANK[c["tier"]],
            not c["git_conflicted"],
            0 if (c["moved_overlap_p1"] > 0 and c["moved_overlap_p2"] > 0) else 1,
            -min(c["moved_p1"], c["moved_p2"]),
            -(c["moved_p1"] + c["moved_p2"] + 20 * (c["renames_p1"] + c["renames_p2"])),
            -c["overlap_files"],
        )
    )

    with out_csv.open("w", newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=CANDIDATE_FIELDS)
        writer.writeheader()
        writer.writerows(candidates)

    elapsed = time.monotonic() - t0
    print(f"=== SCAN SUMMARY ({args.name}) in {elapsed:.1f}s ===")
    for k, v in stats.items():
        print(f"  {k}: {v}")
    print(f"  total_candidates: {len(candidates)}")
    print(f"  wrote: {out_csv}")


def reset_repo_to(repo: Path, commit: str) -> None:
    run_git(repo, ["merge", "--abort"])
    res = run_git(repo, ["reset", "--hard", "-q", commit])
    if res.returncode != 0:
        raise RuntimeError(f"git reset --hard {commit} failed: {res.stderr}")
    run_git(repo, ["clean", "-fdxq"])


def first_error_line(stderr: str, stdout: str) -> str:
    for text in (stderr, stdout):
        for line in text.splitlines():
            stripped = line.strip()
            if stripped and not stripped.startswith("WARNING:"):
                return stripped[:240]
    return ""


def classify_km_outcome(rc: int, stdout: str, stderr: str) -> Tuple[str, str]:
    if rc == 1:
        if "Merge conflicts and converging moves found, handing over for manual resolution..." in stdout:
            return "CONFLICT_AND_CONVERGENCE", ""
        if "Converging moves found, handing over for manual resolution..." in stdout:
            return "CONVERGENCE_ONLY", ""
        if "Merge conflicts found, handing over for manual resolution..." in stdout:
            return "CONFLICT_ONLY", ""
        if "Successful merge, leaving merged changes in the index for review..." in stdout:
            return "CLEAN", ""
        return "UNKNOWN_RC1", first_error_line(stderr, stdout)
    if rc == 0:
        return "NOOP_OR_FF", ""
    if rc == 3:
        return "ERROR", first_error_line(stderr, stdout)
    return "CRASH", first_error_line(stderr, stdout)


def scan_markers(repo: Path, rel_paths: Set[str]) -> Tuple[int, int, List[str]]:
    conflict_hunks = 0
    convergence_hunks = 0
    convergence_excerpts: List[str] = []
    for rel in sorted(rel_paths):
        full = repo / rel
        if not full.is_file() or full.is_symlink():
            continue
        try:
            data = full.read_bytes()
        except OSError:
            continue
        lines = data.splitlines()
        for i, line in enumerate(lines):
            if line.startswith(b"<<<<<<<"):
                conflict_hunks += 1
            elif line.startswith(b"{{{{{{{"):
                convergence_hunks += 1
                start = max(0, i - 2)
                end = min(len(lines), i + 25)
                snippet = b"\n".join(lines[start:end]).decode("utf-8", errors="replace")
                convergence_excerpts.append(f"--- {rel}:{i+1} ---\n{snippet}")
    return conflict_hunks, convergence_hunks, convergence_excerpts


def diff_files_against_ref(repo: Path, ref: str) -> List[str]:
    if not ref:
        return []
    res = run_git(repo, ["diff", "--no-ext-diff", "--name-only", ref])
    files = {line for line in res.stdout.splitlines() if line} if res.returncode == 0 else set()
    st = run_git(repo, ["status", "--porcelain"])
    if st.returncode == 0:
        for line in st.stdout.splitlines():
            if line.startswith("?? "):
                files.add(line[3:])
    return sorted(files)


def select_candidates(rows: List[Dict], max_runs: int, max_tier_a: int, max_tier_b: int) -> List[Dict]:
    tier_a = [r for r in rows if r["tier"] == "A_two_sided_moves"]
    tier_b = [r for r in rows if r["tier"] == "B_git_conflict_with_moves"]
    tier_c = [r for r in rows if r["tier"] == "C_move_vs_edit"]

    selected: List[Dict] = []
    selected.extend(tier_a[:max_tier_a])
    selected.extend(tier_b[:max_tier_b])

    remaining_slots = max_runs - len(selected)
    if remaining_slots > 0:
        selected.extend(tier_c[:remaining_slots])

    remaining_slots = max_runs - len(selected)
    if remaining_slots > 0:
        extra_pool = tier_a[max_tier_a:] + tier_b[max_tier_b:]
        selected.extend(extra_pool[:remaining_slots])

    return selected[:max_runs]


def cmd_replay(args: argparse.Namespace) -> None:
    repo = Path(args.repo)
    enforce_replay_safety(repo, allow_non_tmp=args.allow_non_tmp)

    staged_jars = Path(args.staged_jars) if args.staged_jars else DEFAULT_STAGED_JARS
    if not staged_jars.is_dir() or not list(staged_jars.glob("kinetic-merge*.jar")):
        print(
            f"ERROR: Staged JARs not found in {staged_jars}.\n"
            f"Run: sbt \"; project gitCliApplication ; stagedJarsForJReleaserDirectory\"",
            file=sys.stderr,
        )
        sys.exit(2)

    out_dir = Path(args.out_dir)
    cand_csv = out_dir / f"{args.name}-candidates.csv"
    res_csv = out_dir / f"{args.name}-results.csv"
    logs_dir = out_dir / f"{args.name}-logs"
    logs_dir.mkdir(parents=True, exist_ok=True)

    with cand_csv.open("r", newline="") as fh:
        all_candidates = list(csv.DictReader(fh))

    selected = select_candidates(all_candidates, args.max_runs, args.max_tier_a, args.max_tier_b)
    print(f"=== REPLAYING {len(selected)} CANDIDATES ({args.name}) ===")
    tier_counts: Dict[str, int] = {}
    for s in selected:
        tier_counts[s["tier"]] = tier_counts.get(s["tier"], 0) + 1
    print(f"  selected by tier: {tier_counts}")

    classpath = f"{staged_jars}/*"
    re_files_merged = re.compile(r"Files merged:\s*(\d+)\s*\(Completed in:\s*([^)]+)\)")
    re_post_align = re.compile(r"Post-alignment merge processing:\s*\d+\s*\(Completed in:\s*([^)]+)\)")

    results: List[Dict] = []
    with res_csv.open("w", newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=RESULT_FIELDS)
        writer.writeheader()
        fh.flush()

        for idx, cand in enumerate(selected, 1):
            sha = cand["sha"]
            p1 = cand["p1"]
            p2 = cand["p2"]
            base = cand["base"]
            git_conflicted = cand["git_conflicted"] == "True"
            git_matches_truth = cand["git_matches_truth"] == "True"
            git_tree_oid = cand["git_tree_oid"]

            reset_repo_to(repo, p1)
            all_changed = changed_files(repo, base, p1) | changed_files(repo, base, p2)

            cmd = [
                "java",
                "-Xmx8G",
                "-Dlogback-root-level=ERROR",
                "-cp",
                classpath,
                "com.sageserpent.kineticmerge.gitCliApplication.Main",
                "--no-progress",
                "--no-diagram",
                "--no-commit",
                "--report",
                p2,
            ]

            t0 = time.monotonic()
            timed_out = False
            try:
                proc = subprocess.run(
                    cmd,
                    cwd=str(repo),
                    capture_output=True,
                    text=True,
                    errors="replace",
                    timeout=args.timeout,
                )
                rc = proc.returncode
                stdout = proc.stdout
                stderr = proc.stderr
            except subprocess.TimeoutExpired as exc:
                timed_out = True
                rc = 124
                stdout = (exc.stdout or b"").decode("utf-8", errors="replace") if isinstance(exc.stdout, bytes) else (exc.stdout or "")
                stderr = (exc.stderr or b"").decode("utf-8", errors="replace") if isinstance(exc.stderr, bytes) else (exc.stderr or "")
            elapsed = time.monotonic() - t0

            if timed_out:
                outcome, err_summary = "TIMEOUT", f"Timed out after {args.timeout}s"
            else:
                outcome, err_summary = classify_km_outcome(rc, stdout, stderr)

            km_single = stdout.count("Single move of:")
            km_div = stdout.count("Divergent move of:")
            km_amb = stdout.count("Ambiguous moves of:") + stdout.count("Ambiguous divergent moves of:")
            km_moves_total = km_single + km_div + km_amb

            m_fm = re_files_merged.search(stdout)
            files_merged = m_fm.group(1) if m_fm else ""
            files_merged_time = m_fm.group(2) if m_fm else ""
            m_pa = re_post_align.search(stdout)
            post_align_time = m_pa.group(1) if m_pa else ""

            conflict_hunks, convergence_hunks, conv_excerpts = scan_markers(repo, all_changed)

            diff_truth_list = diff_files_against_ref(repo, sha)
            diff_git_list = diff_files_against_ref(repo, git_tree_oid) if git_tree_oid else []

            row = {
                "tier": cand["tier"],
                "sha": sha,
                "p1": p1,
                "p2": p2,
                "base": base,
                "total_changed_files": cand["total_changed_files"],
                "overlap_files": cand["overlap_files"],
                "moved_p1": cand["moved_p1"],
                "moved_p2": cand["moved_p2"],
                "renames_p1": cand["renames_p1"],
                "renames_p2": cand["renames_p2"],
                "git_conflicted": git_conflicted,
                "git_matches_truth": git_matches_truth,
                "km_outcome": outcome,
                "km_exit_code": rc,
                "elapsed_s": f"{elapsed:.2f}",
                "files_merged": files_merged,
                "files_merged_time": files_merged_time,
                "post_align_time": post_align_time,
                "km_moves_total": km_moves_total,
                "km_moves_single": km_single,
                "km_moves_divergent": km_div,
                "km_moves_ambiguous": km_amb,
                "conflict_hunks": conflict_hunks,
                "convergence_hunks": convergence_hunks,
                "diff_files_vs_truth": len(diff_truth_list),
                "diff_files_vs_git": len(diff_git_list) if git_tree_oid else "",
                "error_summary": err_summary,
                "subject": cand["subject"],
            }
            writer.writerow(row)
            fh.flush()
            results.append(row)

            is_interesting = (
                outcome in ("CONVERGENCE_ONLY", "CONFLICT_AND_CONVERGENCE", "ERROR", "CRASH", "TIMEOUT", "UNKNOWN_RC1")
                or convergence_hunks > 0
                or (git_conflicted and outcome == "CLEAN")
                or (not git_conflicted and (outcome != "CLEAN" or len(diff_git_list) > 0))
            )
            if is_interesting:
                log_path = logs_dir / f"{sha[:10]}.log"
                with log_path.open("w") as lf:
                    lf.write(f"SHA: {sha}\nP1: {p1}\nP2: {p2}\nBASE: {base}\n")
                    lf.write(f"SUBJECT: {cand['subject']}\n")
                    lf.write(f"TIER: {cand['tier']} | git_conflicted={git_conflicted} | git_matches_truth={git_matches_truth}\n")
                    lf.write(f"KM_OUTCOME: {outcome} (rc={rc}, {elapsed:.2f}s) | moves={km_moves_total} | conflicts={conflict_hunks} | convergences={convergence_hunks}\n")
                    lf.write(f"DIFF_VS_TRUTH ({len(diff_truth_list)}): {diff_truth_list}\n")
                    lf.write(f"DIFF_VS_GIT ({len(diff_git_list) if git_tree_oid else 'N/A'}): {diff_git_list}\n")
                    if conv_excerpts:
                        lf.write("\n=== CONVERGENCE EXCERPTS ===\n")
                        lf.write("\n\n".join(conv_excerpts) + "\n")
                    lf.write("\n=== STDOUT ===\n" + stdout)
                    lf.write("\n=== STDERR ===\n" + stderr)

            tag = ""
            if outcome in ("CONVERGENCE_ONLY", "CONFLICT_AND_CONVERGENCE") or convergence_hunks > 0:
                tag = " *** CONVERGENCE ***"
            elif git_conflicted and outcome == "CLEAN":
                tag = f" [KM clean on conflicted merge! truth_diff={len(diff_truth_list)}]"
            elif outcome in ("ERROR", "CRASH", "TIMEOUT"):
                tag = f" [{outcome}: {err_summary[:80]}]"
            elif not git_conflicted and outcome != "CLEAN":
                tag = " [KM conflicted where git merge-tree clean]"
            print(
                f"[{idx:02d}/{len(selected):02d}] {sha[:10]} {cand['tier'][0]} "
                f"git={'CONF' if git_conflicted else ('TRUTH' if git_matches_truth else 'CLEAN')} "
                f"km={outcome:<12} moves={km_moves_total:<3} "
                f"c={conflict_hunks:<2} v={convergence_hunks:<2} "
                f"diff_t={len(diff_truth_list):<2} {elapsed:5.2f}s{tag}",
                flush=True,
            )

    if selected:
        reset_repo_to(repo, selected[0]["p1"])

    print(f"\n=== REPLAY SUMMARY ({args.name}) ===")
    outcomes: Dict[str, int] = {}
    for r in results:
        outcomes[r["km_outcome"]] = outcomes.get(r["km_outcome"], 0) + 1
    for k, v in sorted(outcomes.items()):
        print(f"  {k}: {v}")
    km_clean_on_git_conf = [r for r in results if r["git_conflicted"] and r["km_outcome"] == "CLEAN"]
    km_clean_exact = [r for r in km_clean_on_git_conf if r["diff_files_vs_truth"] == 0]
    git_clean_km_conflict = [r for r in results if (not r["git_conflicted"]) and r["km_outcome"] == "CONFLICT_ONLY"]
    git_clean_km_diff = [r for r in results if (not r["git_conflicted"]) and r["km_outcome"] == "CLEAN" and r["diff_files_vs_git"] not in ("", 0)]
    convergences = [r for r in results if r["km_outcome"] in ("CONVERGENCE_ONLY", "CONFLICT_AND_CONVERGENCE") or r["convergence_hunks"] > 0]
    print(f"  convergences_found: {len(convergences)}")
    print(f"  km_clean_where_git_conflicted: {len(km_clean_on_git_conf)} (exact_truth_match={len(km_clean_exact)})")
    print(f"  km_conflicted_where_git_clean: {len(git_clean_km_conflict)}")
    print(f"  km_clean_but_differs_from_git: {len(git_clean_km_diff)}")
    print(f"  results_csv: {res_csv}")


def main() -> None:
    parser = argparse.ArgumentParser()
    sub = parser.add_subparsers(dest="mode", required=True)

    p_scan = sub.add_parser("scan")
    p_scan.add_argument("--repo", required=True)
    p_scan.add_argument("--name", required=True)
    p_scan.add_argument("--limit", type=int, default=2500)
    p_scan.add_argument("--max-files", type=int, default=60)
    p_scan.add_argument("--out-dir", required=True)

    p_rep = sub.add_parser("replay")
    p_rep.add_argument("--repo", required=True)
    p_rep.add_argument("--name", required=True)
    p_rep.add_argument("--staged-jars", default="")
    p_rep.add_argument("--out-dir", required=True)
    p_rep.add_argument("--max-runs", type=int, default=40)
    p_rep.add_argument("--max-tier-a", type=int, default=20)
    p_rep.add_argument("--max-tier-b", type=int, default=15)
    p_rep.add_argument("--timeout", type=int, default=120)
    p_rep.add_argument("--allow-non-tmp", action="store_true")

    args = parser.parse_args()
    if args.mode == "scan":
        cmd_scan(args)
    else:
        cmd_replay(args)


if __name__ == "__main__":
    main()
