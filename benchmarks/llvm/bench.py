#!/usr/bin/env python3
"""Benchmarks of llvm_of_ocaml against ocamlopt (flambda -O3 and vanilla).

  bench.py fetch                 sources of the third-party benchmarks
  bench.py build [--only ..]     native executables and llvm_of_ocaml ones
  bench.py run [--runs N] ...    interleaved runs, one JSON line per sample
  bench.py report FILE.jsonl     tables (Markdown) and optional HTML chart

Environment: BENCH_ROOT (work directory), FLAMBDA_SWITCH, VANILLA_SWITCH,
LLOO (llvm_of_ocaml executable, default: the one built from this repository),
CAMLBOY_SRC (directory of the headless CAMLBOY benchmark).
"""
import argparse, glob, hashlib, json, math, os, platform, random, re, shutil, statistics
import signal, subprocess, sys, time
from pathlib import Path

import suite

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent
ROOT = Path(os.environ.get("BENCH_ROOT", "~/llvm-work/bench2")).expanduser()
SRC, BUILD, RUN, RESULTS = ROOT / "src", ROOT / "build", ROOT / "run", ROOT / "results"
SWITCHES = {"flambda": os.environ.get("FLAMBDA_SWITCH", "llvm-flambda"),
            "vanilla": os.environ.get("VANILLA_SWITCH", "llvm-vanilla")}
REF = "flambda"
SANDMARK_COMMIT = "5605805954a00497ed197c930641cddd580e1507"
OPAM_SOURCES = {"menhir": "menhir.20260209", "alt-ergo": "alt-ergo.2.4.3", "cpdf": "cpdf.2.9.4",
                "ocamlformat": "ocamlformat.0.30.0", "odoc": "odoc.3.2.2",
                "js_of_ocaml": "js_of_ocaml-compiler.6.5.0"}
PREPARE = {"alt-ergo": [["sh", "configure"]]}
CAPI_BC = """
CAMLprim value test_many_args_noalloc_bc(value *v, int n) {
  (void)n;
  return test_many_args_noalloc_nc(v[0], v[1], v[2], v[3], v[4], v[5], v[6]);
}
"""
JOBS = os.environ.get("JOBS", "8")
LLVM_FLAGS = {"llvm": [], "llvm-o3": ["--opt", "3"]}
_envs = {}


def is_llvm(variant):
    return variant in LLVM_FLAGS


def base_variant(variant):
    return "llvm" if is_llvm(variant) else variant


def env(variant):
    sw = SWITCHES["flambda" if is_llvm(variant) else variant]
    if sw not in _envs:
        out = subprocess.run(["opam", "env", f"--switch={sw}", "--set-switch", "--sexp"],
                             capture_output=True, text=True, check=True).stdout
        e = dict(os.environ)
        for k, v in re.findall(r'\(\s*"([^"]+)"\s+"((?:[^"\\]|\\.)*)"\s*\)', out):
            e[k] = v.replace('\\"', '"').replace("\\\\", "\\")
        e.pop("OCAMLPARAM", None)
        _envs[sw] = e
    return dict(_envs[sw])


def prefix(variant):
    return Path(env(variant)["OPAM_SWITCH_PREFIX"])


def sh(cmd, cwd=None, e=None, log=None, timeout=None):
    r = subprocess.run([str(c) for c in cmd], cwd=cwd, env=e, capture_output=True, text=True,
                       timeout=timeout)
    if log:
        Path(log).write_text(r.stdout + r.stderr)
    if r.returncode != 0:
        raise RuntimeError(f"{' '.join(map(str, cmd))}\n{(r.stdout + r.stderr)[-3000:]}")
    return r


def copy(src, dst):
    dst = Path(dst)
    if dst.is_dir():
        dst = dst / Path(src).name
    if dst.exists():
        dst.unlink()
    shutil.copy(src, dst)


def lloo_exe():
    return Path(os.environ.get("LLOO", REPO / "_build/default/compiler/bin-llvm_of_ocaml/llvm_of_ocaml.exe"))


# fetch

def fetch():
    SRC.mkdir(parents=True, exist_ok=True)
    sm = SRC / "sandmark"
    if not sm.exists():
        sh(["git", "clone", "-q", "https://github.com/ocaml-bench/sandmark.git", sm])
    sh(["git", "checkout", "-q", SANDMARK_COMMIT], cwd=sm)
    for name, pkg in OPAM_SOURCES.items():
        if not (SRC / name).exists():
            sh(["opam", "source", f"--switch={SWITCHES[REF]}", pkg, "--dir", SRC / name])
            print("fetched", pkg, flush=True)
    cb = SRC / "camlboy"
    if not cb.exists():
        shutil.copytree(Path(os.environ.get("CAMLBOY_SRC", "~/llvm-work/bench/ext/camlboy")).expanduser(), cb)


# build

def project_dir(variant, project):
    return BUILD / ("flambda" if is_llvm(variant) else variant) / "proj" / project


def prepare_project(variant, project):
    d = project_dir(variant, project)
    if d.exists():
        shutil.rmtree(d)
    d.parent.mkdir(parents=True, exist_ok=True)
    if project == "sandmark":
        (d / "benchmarks").mkdir(parents=True)
        copy(SRC / "sandmark/dune-project", d)
        for sub in suite.SANDMARK_DIRS:
            shutil.copytree(SRC / "sandmark/benchmarks" / sub, d / "benchmarks" / sub)
        for f in [*d.rglob("dune"), *d.rglob("*.inc")]:
            t = f.read_text()
            if "(flags" not in t:
                t = re.sub(r"\(ocamlopt_flags ([^()]*)\)", r"(flags (:standard \1))", t)
            f.write_text(t)
        for f in d.rglob("*.inc"):
            sh([sys.executable, "-I", HERE / "addbyte.py", "--file", f])
        with open(d / "benchmarks/simple-tests/ocamlcapi.c", "a") as f:
            f.write(CAPI_BC)
    else:
        shutil.copytree(SRC / project, d, ignore=shutil.ignore_patterns("_build", "_opam", ".git"))
    sh([sys.executable, "-I", HERE / "addbyte.py", "."], cwd=d)
    for cmd in PREPARE.get(project, []):
        sh(cmd, cwd=d, e=env(variant))
    return d


def build_project(variant, project, exes, log):
    d = prepare_project(variant, project)
    e = env(variant)
    if variant == "flambda":
        e["OCAMLPARAM"] = "_,O3=1"
    targets = [f"./{x}.exe" for x in exes] + ([f"./{x}.bc" for x in exes] if variant == REF else [])
    t = time.perf_counter()
    try:
        sh(["dune", "build", "--profile", "release", "--root", ".", "-j", JOBS, *targets], cwd=d,
           e=e, log=log)
    except RuntimeError:
        print(f"errors while building {project} ({variant}), see {log}", flush=True)
    return time.perf_counter() - t


def build_lloo_repo():
    e = env("flambda")
    e["OCAMLPARAM"] = "_,O3=1"
    sh(["dune", "build", "--profile", "release", "-j", JOBS,
        "compiler/bin-llvm_of_ocaml/llvm_of_ocaml.exe",
        "compiler/bin-llvm_of_ocaml/llvm_of_ocaml.bc"], cwd=REPO, e=e)


def exe_path(variant, b):
    if b.project == "micro":
        return BUILD / variant / "micro" / b.exe / f"{b.exe}.exe"
    if b.project == "switch":
        return BUILD / variant / "switch" / f"{b.exe}.exe"
    if b.project == "lloo":
        if is_llvm(variant):
            return BUILD / variant / "lloo" / "llvm_of_ocaml.exe"
        return REPO / "_build/default" / f"{b.exe}.exe"
    if is_llvm(variant):
        return BUILD / variant / b.project / f"{b.exe}.exe"
    return project_dir(variant, b.project) / "_build/default" / f"{b.exe}.exe"


def bc_path(b, variant="llvm"):
    if b.project == "micro":
        return BUILD / variant / "micro" / b.exe / f"{b.exe}.bc"
    if b.project == "switch":
        return prefix("flambda") / "bin" / f"{b.exe}.byte"
    if b.project == "lloo":
        return REPO / "_build/default" / f"{b.exe}.bc"
    return project_dir(REF, b.project) / "_build/default" / f"{b.exe}.bc"


def lloo(b, variant, record):
    bc = bc_path(b, variant)
    out = exe_path(variant, b)
    out.parent.mkdir(parents=True, exist_ok=True)
    e = env(variant)
    root = project_dir(REF, b.project) / "_build/default"
    if root.exists():
        dlls = sorted({str(p.parent) for p in root.rglob("dll*.so")})
        e["CAML_LD_LIBRARY_PATH"] = ":".join(dlls + [e.get("CAML_LD_LIBRARY_PATH", "")])
    cmd = [lloo_exe(), *LLVM_FLAGS[variant], bc, "-o", out]
    for l in b.cclibs:
        cmd += ["-cclib", l]
    t = time.perf_counter()
    sh(cmd, cwd=out.parent, e=e, log=str(out) + ".log", timeout=3600)
    record(b, variant, time.perf_counter() - t, out)


def build_micro(b, variant, record):
    d = BUILD / variant / "micro" / b.exe
    d.mkdir(parents=True, exist_ok=True)
    src = HERE / "micro" / f"{b.exe}.ml"
    if not src.exists():
        src = REPO / "benchmarks/sources/ml" / f"{b.exe}.ml"
    copy(src, d / f"{b.exe}.ml")
    pkg = ["-package", ",".join(b.packages), "-linkpkg"] if b.packages else []
    t = time.perf_counter()
    if is_llvm(variant):
        sh(["ocamlfind", "ocamlc", "-w", "-a", *pkg, f"{b.exe}.ml", "-o", f"{b.exe}.bc"], d, env(variant))
        dt = time.perf_counter() - t
        lloo(b, variant, lambda b, v, s, out: record(b, v, s + dt, out))
    else:
        opt = ["-O3"] if variant == "flambda" else []
        sh(["ocamlfind", "ocamlopt", *opt, "-w", "-a", *pkg, f"{b.exe}.ml", "-o", f"{b.exe}.exe"], d,
           env(variant))
        record(b, variant, time.perf_counter() - t, d / f"{b.exe}.exe")


def build_switch(b, variant, record):
    if is_llvm(variant):
        return lloo(b, variant, record)
    out = exe_path(variant, b)
    out.parent.mkdir(parents=True, exist_ok=True)
    copy(prefix(variant) / "bin" / f"{b.exe}.opt", out)
    record(b, variant, None, out)


def make_inputs():
    d = BUILD / "inputs"
    d.mkdir(parents=True, exist_ok=True)
    with open(d / "big.ml", "w") as f:
        for m in suite.MICRO:
            p = HERE / "micro" / f"{m}.ml"
            if not p.exists():
                p = REPO / "benchmarks/sources/ml" / f"{m}.ml"
            if m in suite.MICRO_PACKAGES or m.startswith("effects"):
                continue
            f.write(f"module M_{m} = struct\n{p.read_text()}\nend\n\n")
    copy(prefix(REF) / "bin" / "ocamlc.byte", d / "ocamlc.byte")
    cb = SRC / "camlboy"
    for f in cb.glob("*.gb"):
        copy(f, d / f.name)
    fmt = d / "ocamlformat"
    if fmt.exists():
        shutil.rmtree(fmt)
    fmt.mkdir()
    for f in sorted((SRC / "ocamlformat/lib").glob("*.ml"))[:60]:
        copy(f, fmt / f.name)
    copy(HERE / "odoc.sh", d / "odoc.sh")
    cmti = d / "odoc-cmti"
    cmti.mkdir(exist_ok=True)
    for f in (prefix(REF) / "lib/ocaml").glob("stdlib__*.cmti"):
        copy(f, cmti / f.name)
    camlboy_bc = project_dir(REF, "camlboy") / "_build/default/bench/bench.bc"
    if camlboy_bc.exists():
        copy(camlboy_bc, d / "camlboy.bc")
    fasta = project_dir(REF, "sandmark") / "_build/default/benchmarks/benchmarksgame/fasta3.exe"
    if fasta.exists() and not (d / "fasta5M.txt").exists():
        with open(d / "fasta5M.txt", "w") as f:
            subprocess.run([fasta, "5_000_000"], stdout=f, check=True)


def build(benches, variants):
    BUILD.mkdir(parents=True, exist_ok=True)
    records = BUILD / "builds.jsonl"

    def record(b, variant, seconds, out):
        with open(records, "a") as f:
            f.write(json.dumps(dict(bench=b.name, project=b.project, exe=b.exe, variant=variant,
                                    seconds=seconds, size=out.stat().st_size, time=time.time())) + "\n")

    def fail(what, e):
        print(f"FAILED {what}: {str(e)[-1500:]}", flush=True)

    if "lloo" in {b.project for b in benches}:
        try:
            build_lloo_repo()
        except Exception as e:
            fail("llvm_of_ocaml", e)
    projects = {}
    wanted = {b.project for b in benches}
    for b in suite.all_benches():
        if b.project in wanted and b.project not in ("micro", "switch", "lloo"):
            projects.setdefault(b.project, set()).add(b.exe)
    for variant in [v for v in ("flambda", "vanilla") if v in variants or (v == REF and any(map(is_llvm, variants)))]:
        for p, exes in projects.items():
            try:
                (BUILD / "logs").mkdir(exist_ok=True)
                dt = build_project(variant, p, sorted(exes), BUILD / "logs" / f"{p}-{variant}.log")
                print(f"built {p} ({variant}) in {dt:.0f}s", flush=True)
                for b in benches:
                    if b.project == p and variant in variants:
                        if exe_path(variant, b).exists():
                            record(b, variant, None, exe_path(variant, b))
                        else:
                            print(f"FAILED {b.name} ({variant}): not built", flush=True)
            except Exception as e:
                fail(f"{p} ({variant})", e)
    make_inputs()
    done = set()
    for b in benches:
        for variant in variants:
            if base_variant(variant) not in b.variants:
                continue
            key = (b.project, b.exe, variant)
            try:
                if b.project == "micro":
                    build_micro(b, variant, record)
                elif b.project == "switch":
                    build_switch(b, variant, record)
                elif is_llvm(variant) and key not in done and bc_path(b).exists():
                    lloo(b, variant, record)
                    print(f"compiled {b.project}/{b.exe}", flush=True)
                done.add(key)
            except Exception as e:
                fail(f"{b.name} ({variant})", e)


# run

def expand(args, tmp):
    out = []
    for a in args:
        a = a.format(src=SRC, build=BUILD, tmp=tmp)
        out += sorted(glob.glob(a)) if "*" in a else [a]
    return out


def digest(paths, normalize):
    h = hashlib.sha256()
    for p in paths:
        data = p.read_bytes() if p.exists() else b"<missing>"
        for r in normalize:
            data = re.sub(r.encode(), b"_", data)
        h.update(data)
    return h.hexdigest()


def run_one(b, variant, cpus, timeout):
    tmp = RUN / b.name / variant
    if tmp.exists():
        shutil.rmtree(tmp)
    tmp.mkdir(parents=True)
    for name, target in b.links.items():
        (tmp / name).symlink_to(target.format(src=SRC, build=BUILD))
    exe = exe_path(variant, b)
    prog = ["sh", BUILD / "inputs" / b.script, exe] if b.script else [exe]
    cmd = [BUILD / "pmcrun", "-c", cpus, "-o", tmp / "stdout", "-m", tmp / "metrics.json"]
    if b.stdin:
        cmd += ["-i", b.stdin.format(src=SRC, build=BUILD)]
    cmd += ["--", *prog, *expand(b.args, tmp)]
    e = env(variant)
    e["OCAMLRUNPARAM"] = os.environ.get("BENCH_OCAMLRUNPARAM", "")
    e["OCAMLLIB"] = str(prefix(variant) / "lib/ocaml")
    with open(tmp / "stderr", "w") as err:
        p = subprocess.Popen([str(c) for c in cmd], cwd=tmp, env=e, stderr=err,
                             start_new_session=True)
        try:
            p.wait(timeout=timeout)
            m = json.loads((tmp / "metrics.json").read_text())
        except subprocess.TimeoutExpired:
            os.killpg(p.pid, signal.SIGKILL)
            p.wait()
            m = {"status": "timeout"}
    m["digest"] = (digest([tmp / "stdout"] + [tmp / o for o in b.outputs], b.normalize)
                   if b.check else None)
    return m


def cpu_sets():
    one = os.environ.get("BENCH_CPU", "2")
    many = os.environ.get("BENCH_CPUS4", "4-7")
    return lambda b: one if b.cpus == 1 else many


def git_rev():
    try:
        return sh(["git", "describe", "--always", "--dirty"], cwd=REPO).stdout.strip()
    except Exception:
        return os.environ.get("BENCH_REV")


def run(benches, variants, runs, out, timeout):
    pick = cpu_sets()
    RESULTS.mkdir(parents=True, exist_ok=True)
    llc = subprocess.run(["llc", "--version"], capture_output=True, text=True).stdout
    meta = dict(meta=True, date=time.strftime("%Y-%m-%d %H:%M:%S"), host=platform.node(),
                cpu=next((l.split(":", 1)[1].strip() for l in open("/proc/cpuinfo") if l.startswith("model name")), None),
                repo=git_rev(), llvm=re.search(r"version ([\d.]+)", llc).group(1) if llc else None,
                switches=SWITCHES, runs=runs)
    load1 = float(open("/proc/loadavg").read().split()[0])
    if load1 > 1:
        print(f"warning: load average {load1}, measurements will be noisy", flush=True)
    todo = [(b, v) for b in benches for v in variants
            if base_variant(v) in b.variants and exe_path(v, b).exists()]
    ref = {}
    with open(out, "a") as f:
        f.write(json.dumps(meta) + "\n")
        for r in range(runs):
            random.shuffle(todo)
            by_bench = {}
            for b, v in todo:
                by_bench.setdefault(b.name, (b, []))[1].append(v)
            for b, vs in by_bench.values():
                random.shuffle(vs)
                if r >= 3 and ref.get((b.name, "time"), 0) > 30:
                    continue
                for v in vs:
                    m = run_one(b, v, pick(b), timeout)
                    if v == REF and r == 0:
                        ref[b.name] = m["digest"]
                        ref[(b.name, "time")] = m.get("wall", 0)
                    if v == REF and m.get("wall"):
                        ref[(b.name, "time")] = m["wall"]
                    m.update(bench=b.name, group=b.group, variant=v, round=r)
                    m["ok"] = m["status"] == b.status and (
                        not b.check or b.name not in ref or m["digest"] == ref[b.name])
                    f.write(json.dumps(m) + "\n")
                    f.flush()
                    print(f"[{r}] {b.name:28s} {v:8s} {m.get('wall', float('nan')):8.3f}s"
                          f"{'' if m['ok'] else '  FAIL ' + str(m['status'])}", flush=True)


# report

def load(files):
    samples, meta = {}, None
    for fn in files:
        for line in open(fn):
            r = json.loads(line)
            if r.get("meta"):
                meta = r
                continue
            samples.setdefault(r["bench"], {"group": r["group"]}).setdefault(r["variant"], []).append(r)
    return meta, samples


def med(rs, key):
    xs = [r[key] for r in rs if r.get("ok") and r.get(key) is not None]
    return statistics.median(xs) if xs else None


def boot_ratio(a, b, n=2000):
    if len(a) < 2 or len(b) < 2:
        return None, None
    rnd = random.Random(0)
    rs = sorted(statistics.median(rnd.choices(a, k=len(a))) / statistics.median(rnd.choices(b, k=len(b)))
                for _ in range(n))
    return rs[int(0.025 * n)], rs[int(0.975 * n)]


def gmean(xs):
    xs = [x for x in xs if x]
    return math.exp(sum(map(math.log, xs)) / len(xs)) if xs else float("nan")


def report(files, html, metric, llvm="llvm"):
    meta, samples = load(files)
    incomparable = {b.name: b.incomparable for b in suite.all_benches() if b.incomparable}
    rows = []
    for name, d in samples.items():
        ref = d.get(REF, [])
        row = dict(bench=name, group=d["group"], ref=med(ref, metric),
                   incomparable=incomparable.get(name))
        for v in ("llvm", "vanilla"):
            rs = d.get(llvm if v == "llvm" else v, [])
            row[v] = med(rs, metric)
            row[v + "_ok"] = bool(rs) and all(r.get("ok") for r in rs)
            row[v + "_status"] = next((r["status"] for r in rs if not r.get("ok")), None)
            if row[v] and row["ref"]:
                row[v + "_ratio"] = row[v] / row["ref"]
                a = [r[metric] for r in rs if r.get("ok")]
                b = [r[metric] for r in ref if r.get("ok")]
                row[v + "_ci"] = boot_ratio(a, b)
                for k in ("instructions", "cycles", "maxrss_kb"):
                    x, y = med(rs, k), med(ref, k)
                    row[f"{v}_{k}"] = x / y if x and y else None
        rows.append(row)
    groups = sorted({r["group"] for r in rows}, key=["micro", "sandmark", "parallel", "app"].index)
    print(f"# llvm_of_ocaml vs ocamlopt\n")
    if meta:
        print(f"{meta['date']}, {meta['cpu']}, repository {meta['repo']}, LLVM {meta['llvm']}, "
              f"switches {meta['switches']}; metric: {metric} (median), ratio < 1 = faster than "
              f"flambda -O3; [95% bootstrap interval].\n")
    summary = []
    for g in groups:
        rs = sorted((r for r in rows if r["group"] == g), key=lambda r: r["bench"])
        print(f"\n## {g}\n")
        print(f"| benchmark | flambda (s) | llvm/flambda | interval | instr | cycles | rss | vanilla/flambda |")
        print("|---|---:|---:|---|---:|---:|---:|---:|")
        for r in rs:
            def f(x, p=2):
                return f"{x:.{p}f}" if x is not None else "–"
            lr = r.get("llvm_ratio")
            if not r["llvm_ok"] and r.get("llvm_status") is not None:
                lr_s = f"FAIL ({r['llvm_status']})"
            else:
                lr_s = f(lr) + (" **" if lr and r["llvm_ci"][0] and r["llvm_ci"][0] > 1.02 else "")
                if r["incomparable"]:
                    lr_s += " (n/a)"
            ci = r.get("llvm_ci") or (None, None)
            print(f"| {r['bench']} | {f(r['ref'], 3)} | {lr_s} | {f(ci[0])}–{f(ci[1])} | "
                  f"{f(r.get('llvm_instructions'))} | {f(r.get('llvm_cycles'))} | "
                  f"{f(r.get('llvm_maxrss_kb'))} | {f(r.get('vanilla_ratio'))} |")
        ok = [r for r in rs if r.get("llvm_ratio") and r["llvm_ok"] and not r["incomparable"]]
        lg, vg = gmean([r["llvm_ratio"] for r in ok]), gmean([r.get("vanilla_ratio") for r in ok])
        slower = [r["bench"] for r in ok if r["llvm_ci"][0] and r["llvm_ci"][0] > 1.02]
        summary.append((g, len(ok), lg, vg, slower))
        print(f"\nGeometric mean over {len(ok)}: llvm/flambda {lg:.3f}, vanilla/flambda {vg:.3f}")
    print("\n## Summary\n")
    print("| group | n | llvm/flambda | vanilla/flambda | llvm slower than flambda (> 2%, significant) |")
    print("|---|---:|---:|---:|---|")
    for g, n, lg, vg, slower in summary:
        print(f"| {g} | {n} | {lg:.3f} | {vg:.3f} | {', '.join(slower) or '–'} |")
    allok = [r for r in rows if r.get("llvm_ratio") and r["llvm_ok"] and not r["incomparable"]]
    print(f"\nAll: {len(allok)} programs, llvm/flambda {gmean([r['llvm_ratio'] for r in allok]):.3f}")
    excluded = [r for r in rows if r["incomparable"]]
    if excluded:
        print("\nNot in the means: " + "; ".join(f"{r['bench']} ({r['incomparable']})"
                                                for r in sorted(excluded, key=lambda r: r["bench"])))
    fails = [r["bench"] for r in rows if not r["llvm_ok"]]
    if fails:
        print(f"\nFailed or wrong output with llvm: {', '.join(sorted(fails))}")
    builds = BUILD / "builds.jsonl"
    if builds.exists():
        last = {}
        for line in open(builds):
            r = json.loads(line)
            last[(r["bench"], r["variant"])] = r
        print("\n## Executable size and compile time\n")
        print("| benchmark | flambda size (KiB) | llvm size (KiB) | llvm compile (s) |")
        print("|---|---:|---:|---:|")
        for name in sorted({k[0] for k in last}):
            fl, ll = last.get((name, REF)), last.get((name, llvm))
            if fl and ll and samples.get(name, {}).get("group") == "app":
                print(f"| {name} | {fl['size'] // 1024} | {ll['size'] // 1024} | {ll['seconds'] or 0:.1f} |")
    if html:
        write_html(html, rows, groups, meta, metric)


def write_html(path, rows, groups, meta, metric):
    data = [dict(b=r["bench"], g=r["group"], r=r.get("llvm_ratio"), v=r.get("vanilla_ratio"),
                 lo=(r.get("llvm_ci") or (None, None))[0], hi=(r.get("llvm_ci") or (None, None))[1],
                 ok=r["llvm_ok"]) for r in rows if r.get("llvm_ratio") and not r["incomparable"]]
    tpl = (HERE / "report.html").read_text()
    Path(path).write_text(tpl.replace("__DATA__", json.dumps(data))
                          .replace("__META__", json.dumps(meta or {})).replace("__METRIC__", metric))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("action", choices=["fetch", "build", "run", "report", "list"])
    ap.add_argument("files", nargs="*")
    ap.add_argument("--only", help="comma separated benchmark names or groups")
    ap.add_argument("--skip", help="comma separated benchmark names or groups")
    ap.add_argument("--variants", default="flambda,vanilla,llvm")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--timeout", type=float, default=600)
    ap.add_argument("--out")
    ap.add_argument("--html")
    ap.add_argument("--metric", default="wall")
    ap.add_argument("--llvm", default="llvm", help="the llvm variant of the report")
    a = ap.parse_args()
    benches = suite.all_benches()
    if a.only:
        keep = set(a.only.split(","))
        benches = [b for b in benches if b.name in keep or b.group in keep or b.project in keep]
    if a.skip:
        drop = set(a.skip.split(","))
        benches = [b for b in benches if not (b.name in drop or b.group in drop or b.project in drop)]
    variants = a.variants.split(",")
    if a.action == "list":
        for b in benches:
            print(b.group, b.name, b.project, b.exe, " ".join(b.args))
    elif a.action == "fetch":
        fetch()
    elif a.action == "build":
        BUILD.mkdir(parents=True, exist_ok=True)
        sh(["cc", "-O2", "-o", BUILD / "pmcrun", HERE / "pmcrun.c"])
        build(benches, variants)
    elif a.action == "run":
        out = a.out or RESULTS / time.strftime("%Y%m%d-%H%M%S.jsonl")
        print("results in", out, flush=True)
        run(benches, variants, a.runs, out, a.timeout)
    else:
        report(a.files, a.html, a.metric, a.llvm)


if __name__ == "__main__":
    main()
