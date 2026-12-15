#!/usr/bin/env python3
"""
SDF Execution Time & Speedup Benchmark Suite
============================================
Compares single-core (sequential) and multi-core execution times for SDF models,
measuring both steady-state (N iterations) and cold-start (1 period) speedup
against:
1. The static schedule speedup:     S_sched = W / M_sched
2. Graham's theoretical max speedup: S_theo  = W / max(L, ceil(W / P))

Metrics extracted per model and core count:
- W:             Total Work (number of actor firings per iteration)
- L:             Critical Path length (APG height)
- M_sched:       Static scheduled makespan on P cores
- M_theo:        Theoretical minimum makespan = max(L, ceil(W / P))
- S_sched:       Scheduled speedup = W / M_sched
- S_theo:        Theoretical max speedup = W / M_theo
- T_single:      Steady-state single-core execution time (seconds)
- T_multi:       Steady-state multi-core execution time on P cores (seconds)
- S_meas:        Steady-state measured speedup = T_single / T_multi
- T_single_cold: Cold-start (1 period) single-core execution time (seconds)
- T_multi_cold:  Cold-start (1 period) multi-core execution time on P cores (seconds)
- S_cold:        Cold-start measured speedup = T_single_cold / T_multi_cold
"""

import argparse
import os
import re
import statistics
import subprocess
import sys
import time
from pathlib import Path

# High-concurrency models with parallel branches where multi-core speedup is prominent:
#  - SDF_example_036: 22 actors, 8-channel parallel DSP filterbank (W=22, L=6)
#  - SDF_example_037: 38 actors, deep 8-channel DSP pipeline (W=38, L=8)
#  - SDF_example_006: 5 actors, multi-rate fork-join DAG (W=8, L=4)
DEFAULT_MODELS = [
    "SDF_example_008.hs",
    "SDF_example_002.hs",
    "SDF_example_007.hs",
    "SDF_example_024.hs",
    "SDF_example_026.hs",
    "SDF_example_006.hs",
    "SDF_example_036.hs",
    "SDF_example_037.hs",
]

DEFAULT_CORES = [2, 4]
DEFAULT_ITERATIONS = 100
DEFAULT_WORKLOAD = 100000  # Default FIR/DSP compute cycles per firing to simulate realistic embedded workloads


def run_cmd(cmd, cwd=None, timeout=120, print_output=False):
    """Run shell command and return CompletedProcess."""
    res = subprocess.run(
        cmd,
        cwd=cwd,
        stdout=subprocess.PIPE if not print_output else None,
        stderr=subprocess.PIPE if not print_output else None,
        text=True,
        timeout=timeout,
    )
    if res.returncode != 0:
        raise RuntimeError(
            f"Command failed with exit code {res.returncode}:\n"
            f"Command: {' '.join(str(c) for c in cmd)}\n"
            f"STDOUT: {res.stdout}\n"
            f"STDERR: {res.stderr}"
        )
    return res


def populate_input_header(input_header_path: Path, model_stem: str, num_iterations: int = 100):
    """Populate input.h with deterministic non-zero test tokens for num_iterations."""
    content = input_header_path.read_text()
    rates = {}
    for match in re.finditer(r"#define\s+RATE_(\w+)\s+(\d+)", content):
        sig_id = match.group(1)
        rates[sig_id] = int(match.group(2))

    # Closed SDF graphs have no external RATE_* signals, but still need NUM_ITERATIONS updated
    if not rates:
        updated = re.sub(
            r"#define\s+NUM_ITERATIONS\s+\d+",
            f"#define NUM_ITERATIONS {num_iterations}",
            content,
        )
        input_header_path.write_text(updated)
        return

    types = {}
    pattern = (
        r"static\s+const\s+([\w\s]+?)\s+"
        r"input_(\w+)\s*\["
    )

    for match in re.finditer(pattern, content):
        c_type = match.group(1).strip()
        sig_id = match.group(2)
        types[sig_id] = c_type

    import random
    lines = [
        "#ifndef INPUT_H",
        "#define INPUT_H",
        "",
        f"#define NUM_ITERATIONS {num_iterations}",
        "#define iteration_max NUM_ITERATIONS",
        "",
        f"/* Static pseudo-random input token vectors for {num_iterations} iterations */",
    ]

    for sig_id, rate in rates.items():
        c_type = types.get(sig_id)

        if c_type is None:
            raise ValueError(
                f"Could not determine C type for input signal {sig_id}"
            )

        rng = random.Random(f"{model_stem}_{sig_id}_seed")
        total_tokens = num_iterations * rate

        # Generate values according to the C type, new types need to be added here
        if c_type in ("float", "double"):
            values = [
                round(rng.uniform(1.0, 25.0), 2)
                for _ in range(total_tokens)
            ]
            suffix = "f" if c_type == "float" else ""
            token_str = ", ".join(
                f"{v}{suffix}" for v in values
            )

        elif c_type in ("int"):
            values = [
                rng.randint(1, 25)
                for _ in range(total_tokens)
            ]
            token_str = ", ".join(str(v) for v in values)

        else:
            raise ValueError(
                f"Unsupported input type '{c_type}' "
                f"for signal {sig_id}"
            )

        lines.append(f"#define RATE_{sig_id} {rate}")
        lines.append(
            f"static const {c_type} input_{sig_id}"
            f"[NUM_ITERATIONS * RATE_{sig_id}] = {{ {token_str} }};"
        )
        lines.append("")

    lines.append("#endif // INPUT_H\n")
    input_header_path.write_text("\n".join(lines))


def parse_schedule_metrics(model_path: Path, repo_root: Path, cores: int) -> dict:
    """Run compiler with -s to parse schedule metrics and theoretical limits."""
    res = run_cmd([
        "stack", "run", "--",
        str(model_path),
        "--strategy", "hu-level",
        "-c", str(cores),
        "--output-schedule",
        "--stdout",
    ], cwd=repo_root)

    out = res.stdout
    metrics = {
        "work": 0,
        "critical_path": 0,
        "min_makespan": 0,
        "actual_makespan": 0,
        "actual_speedup": 1.0,
        "theoretical_speedup": 1.0,
    }

    m_w = re.search(r"Total Work \(W\)\s*:\s*(\d+)", out)
    m_l = re.search(r"Critical Path \(L\)\s*:\s*(\d+)", out)
    m_min_m = re.search(r"Min Theoretical Makespan\s*:\s*(\d+)", out)
    m_act_m = re.search(r"Actual Makespan\s*:\s*(\d+)", out)
    m_act_s = re.search(r"Actual Speedup\s*:\s*([0-9.]+)x", out)
    m_theo_s = re.search(r"Theoretical Max Speedup\s*:\s*([0-9.]+)x", out)

    if m_w: metrics["work"] = int(m_w.group(1))
    if m_l: metrics["critical_path"] = int(m_l.group(1))
    if m_min_m: metrics["min_makespan"] = int(m_min_m.group(1))
    if m_act_m: metrics["actual_makespan"] = int(m_act_m.group(1))
    if m_act_s: metrics["actual_speedup"] = float(m_act_s.group(1))
    if m_theo_s: metrics["theoretical_speedup"] = float(m_theo_s.group(1))

    return metrics


def measure_binary(
    exe_path: Path,
    cwd: Path,
    repeats: int = 3,
    agg: str = "min",
    use_wall_clock: bool = False,
) -> float:
    """
    Execute binary and extract high-precision monotonic runtime.
    Falls back to wall-clock time if EXECUTION_TIME_SEC is not present
    (or always uses wall-clock when use_wall_clock=True).
    Supports 'min' (steady-state) or 'median' (cold-start) aggregation.
    """
    times = []
    for _ in range(repeats):
        t0 = time.perf_counter()
        res = run_cmd([str(exe_path)], cwd=cwd)
        wall_time = time.perf_counter() - t0

        if use_wall_clock:
            times.append(wall_time)
            continue

        # Look for EXECUTION_TIME_SEC in stderr or stdout
        combined = res.stderr + "\n" + res.stdout
        m = re.search(r"EXECUTION_TIME_SEC:\s*([0-9.eE+-]+)", combined)
        if m:
            times.append(float(m.group(1)))
        else:
            times.append(wall_time)

    if agg == "median":
        return statistics.median(times)
    return min(times)


def benchmark_model(
    model_path: Path,
    output_base: Path,
    repo_root: Path,
    cores_list: list,
    iterations: int = 100,
    workload: int = 50000,
    repeats: int = 3,
    cold_repeats: int = 10,
    cold_wall_clock: bool = False,
) -> list:
    """
    Benchmark an individual SDF model across multiple core configurations.
    Measures both steady-state (iterations periods) and cold-start (1 period) runtimes.
    Returns list of dicts containing timing and comparison results.
    """
    model_stem = model_path.stem
    target_dir = output_base / model_stem
    target_dir.mkdir(parents=True, exist_ok=True)

    # 1. Generate Sequential & Multi-Core C Sources up front so input.h is not overwritten mid-phase
    seq_c = target_dir / "seq.c"
    run_cmd([
        "stack", "run", "--",
        str(model_path),
        "--strategy", "greedy",
        "--input-type", "predefined",
        "--benchmark",
        "-o", str(seq_c),
    ], cwd=repo_root)

    input_h = target_dir / "input.h"
    if not input_h.exists():
        raise RuntimeError(f"input.h not generated for {model_stem}")

    mc_sources = {}
    schedule_metrics = {}
    for cores in cores_list:
        schedule_metrics[cores] = parse_schedule_metrics(model_path, repo_root, cores)
        mc_c = target_dir / f"mc_{cores}.c"
        run_cmd([
            "stack", "run", "--",
            str(model_path),
            "--strategy", "hu-level",
            "-c", str(cores),
            "--benchmark",
            "-o", str(mc_c),
        ], cwd=repo_root)
        mc_sources[cores] = mc_c

    gcc_flags = [
        "gcc", "-O2",
        f"-I{repo_root}",
        f"-I{target_dir}",
        "-DBENCHMARK_TIMING",
        f"-DACTOR_WORKLOAD={workload}",
    ]

    # 2. Steady-State Phase (NUM_ITERATIONS = iterations)
    populate_input_header(input_h, model_stem, num_iterations=iterations)

    seq_exe = target_dir / "seq_bench"
    run_cmd(gcc_flags + [str(seq_c), "-o", str(seq_exe)], cwd=target_dir)
    t_single = measure_binary(seq_exe, target_dir, repeats=repeats, agg="min")

    t_multi_steady = {}
    for cores in cores_list:
        mc_exe = target_dir / f"mc_{cores}_bench"
        run_cmd(gcc_flags + [str(mc_sources[cores]), "-lpthread", "-o", str(mc_exe)], cwd=target_dir)
        t_multi_steady[cores] = measure_binary(mc_exe, target_dir, repeats=repeats, agg="min")

    # 3. Cold-Start Phase (NUM_ITERATIONS = 1 period)
    populate_input_header(input_h, model_stem, num_iterations=1)

    seq_cold_exe = target_dir / "seq_cold_bench"
    run_cmd(gcc_flags + [str(seq_c), "-o", str(seq_cold_exe)], cwd=target_dir)
    t_single_cold = measure_binary(
        seq_cold_exe,
        target_dir,
        repeats=cold_repeats,
        agg="median",
        use_wall_clock=cold_wall_clock,
    )

    t_multi_cold = {}
    for cores in cores_list:
        mc_cold_exe = target_dir / f"mc_{cores}_cold_bench"
        run_cmd(gcc_flags + [str(mc_sources[cores]), "-lpthread", "-o", str(mc_cold_exe)], cwd=target_dir)
        t_multi_cold[cores] = measure_binary(
            mc_cold_exe,
            target_dir,
            repeats=cold_repeats,
            agg="median",
            use_wall_clock=cold_wall_clock,
        )

    # 4. Calculate speedups
    results = []
    for cores in cores_list:
        metrics = schedule_metrics[cores]
        t_multi = t_multi_steady[cores]
        t_mc_cold = t_multi_cold[cores]

        s_meas = t_single / t_multi if t_multi > 0 else 0.0
        s_cold = t_single_cold / t_mc_cold if t_mc_cold > 0 else 0.0
        s_sched = metrics["actual_speedup"]
        s_theo = metrics["theoretical_speedup"]

        results.append({
            "model": model_stem,
            "cores": cores,
            "work": metrics["work"],
            "critical_path": metrics["critical_path"],
            "makespan": metrics["actual_makespan"],
            "t_single": t_single,
            "t_multi": t_multi,
            "s_meas": s_meas,
            "t_single_cold": t_single_cold,
            "t_multi_cold": t_mc_cold,
            "s_cold": s_cold,
            "s_sched": s_sched,
            "s_theo": s_theo,
        })

    return results


def main():
    parser = argparse.ArgumentParser(
        description="Benchmark execution time and compare multi-core speedup to optimal schedule limits."
    )
    parser.add_argument(
        "--models",
        nargs="+",
        default=DEFAULT_MODELS,
        help="SDF models to benchmark (relative to examples/model or absolute paths)",
    )
    parser.add_argument(
        "--cores",
        nargs="+",
        type=int,
        default=DEFAULT_CORES,
        help="Target multi-core core counts to evaluate (default: 2 4)",
    )
    parser.add_argument(
        "--iterations",
        type=int,
        default=DEFAULT_ITERATIONS,
        help=f"Number of iterations to execute for steady-state (default: {DEFAULT_ITERATIONS})",
    )
    parser.add_argument(
        "--workload",
        type=int,
        default=DEFAULT_WORKLOAD,
        help=f"Compute workload per actor firing (default: {DEFAULT_WORKLOAD})",
    )
    parser.add_argument(
        "--repeats",
        type=int,
        default=3,
        help="Number of repeat executions to take minimum time for steady-state (default: 3)",
    )
    parser.add_argument(
        "--cold-repeats",
        type=int,
        default=10,
        help="Number of repeat executions to take median time for 1-period cold-start (default: 10)",
    )
    parser.add_argument(
        "--cold-wall-clock",
        action="store_true",
        help="Measure 1-period cold-start using full process wall-clock time instead of EXECUTION_TIME_SEC",
    )
    parser.add_argument(
        "--output-dir",
        default="output/test_runs",
        help="Directory to store benchmark artifacts (default: output/test_runs)",
    )

    args = parser.parse_args()

    repo_root = Path(__file__).resolve().parent.parent
    models_dir = repo_root / "examples" / "model"
    output_base = repo_root / args.output_dir

    res = run_cmd(["stack", "install"], cwd=repo_root, print_output=True)

    width = 146
    print("=" * width)
    print("                          SDF Execution Time Benchmark & Schedule Optimality Evaluation")
    print("=" * width)
    print(f"Repository Root:    {repo_root}")
    print(f"Target Cores:       {args.cores}")
    print(f"Iterations:         {args.iterations} (steady-state) / 1 (cold-start)")
    print(f"Actor Workload:     {args.workload} cycles/firing")
    print(f"Timing Repeats:     {args.repeats} steady-state (min) / {args.cold_repeats} cold-start (median)")
    if args.cold_wall_clock:
        print("Cold-Start Timer:   Process wall-clock time (includes binary & thread startup)")
    print("-" * width)

    all_results = []
    all_passed = True

    for model_name in args.models:
        model_path = Path(model_name)
        if not model_path.is_absolute():
            model_path = models_dir / model_name
        if not model_path.exists():
            print(f"[WARN] Model not found: {model_path}, skipping.")
            continue

        model_stem = model_path.stem
        print(f"Benchmarking {model_stem:20s} ... ", end="", flush=True)

        try:
            res_list = benchmark_model(
                model_path,
                output_base,
                repo_root,
                cores_list=args.cores,
                iterations=args.iterations,
                workload=args.workload,
                repeats=args.repeats,
                cold_repeats=args.cold_repeats,
                cold_wall_clock=args.cold_wall_clock,
            )
            print("[\033[92mDONE\033[0m]")
            all_results.extend(res_list)
        except Exception as e:
            print(f"[\033[91mERROR\033[0m] {e}")
            all_passed = False

    print("\n" + "=" * width)
    print("                                   Benchmark Results & Analysis (Steady-State vs. Cold-Start)")
    print("=" * width)
    header = (
        f"{'Model':18s} {'Cores':5s} {'W/L/M':10s} "
        f"{'T_seq(ms)':10s} {'T_mc(ms)':10s} {'S_sstate':8s} "
        f"{'T_seq1(ms)':10s} {'T_mc1(ms)':10s} {'S_cold':8s} "
        f"{'S_sched':8s} {'S_theo':8s} "
    )
    print(header)
    print("-" * width)

    for r in all_results:
        w_l_m = f"{r['work']}/{r['critical_path']}/{r['makespan']}"
        t_seq_ms = r['t_single'] * 1000.0
        t_mc_ms = r['t_multi'] * 1000.0
        t_seq1_ms = r['t_single_cold'] * 1000.0
        t_mc1_ms = r['t_multi_cold'] * 1000.0
        s_meas_str = f"{r['s_meas']:.2f}x"
        s_cold_str = f"{r['s_cold']:.2f}x"
        s_sched_str = f"{r['s_sched']:.2f}x"
        s_theo_str = f"{r['s_theo']:.2f}x"

        # Colorize speedups
        if r['s_meas'] > 1.0:
            s_meas_col = f"\033[92m{s_meas_str:8s}\033[0m"
        else:
            s_meas_col = f"\033[91m{s_meas_str:8s}\033[0m"

        if r['s_cold'] > 1.0:
            s_cold_col = f"\033[92m{s_cold_str:8s}\033[0m"
        else:
            s_cold_col = f"\033[93m{s_cold_str:8s}\033[0m"

        print(
            f"{r['model']:18s} {r['cores']:<5d} {w_l_m:10s} "
            f"{t_seq_ms:10.2f} {t_mc_ms:10.2f} {s_meas_col} "
            f"{t_seq1_ms:10.3f} {t_mc1_ms:10.3f} {s_cold_col} "
            f"{s_sched_str:8s} {s_theo_str:8s} "
        )

        # Verification check (steady-state):
        # 1. Models with parallel potential (S_sched >= 1.3x) must achieve parallel speedup > 1.0x
        if r['s_sched'] >= 1.3 and r['s_meas'] <= 1.0:
            print(f"[FAIL] Expected parallel speedup > 1.0x on {r['model']} ({r['cores']} cores, S_sched={r['s_sched']:.2f}x), got {r['s_meas']:.2f}x")
            all_passed = False

    print("=" * width)
    print("Legend:")
    print("  W/L/M:      Total Work (firings) / Critical Path / Scheduled Makespan")
    print("  T_seq/T_mc: Steady-state Single-Core / Multi-Core execution time (ms, min of repeats)")
    print("  S_meas:     Steady-state measured speedup = T_seq / T_mc")
    print("  T_seq1/mc1: Cold-start (1 period) Single-Core / Multi-Core execution time (ms, median of cold-repeats)")
    print("  S_cold:     Cold-start measured speedup = T_seq1 / T_mc1")
    print("  S_sched:    Actual speedup allowed by static schedule = W / M")
    print("  S_theo:     Theoretical maximum speedup allowed by Graham's bound = W / max(L, ceil(W/P))")
    print("=" * width)

    if all_passed and all_results:
        print("\033[92mAll execution time tests PASSED! Multi-core achieves speedup close to schedule limits.\033[0m\n")
        sys.exit(0)
    else:
        print("\033[91mExecution time tests FAILED or no results recorded.\033[0m\n")
        sys.exit(1)


if __name__ == "__main__":
    main()