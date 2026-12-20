#!/usr/bin/env python3
"""Benchmarks of the wasm backend of c_of_ocaml against ocamlopt and ocaml-emcc.

  bench.py fetch                 sources of the third-party benchmarks
  bench.py build [--only ..]     native executables, bytecode and the wasm variants
  bench.py run [--runs N] ...    interleaved runs, one JSON line per sample
  bench.py report FILE.jsonl     tables (Markdown)

Variants: flambda (ocamlopt -O3), emcc (ocaml-emcc link, through C and emcc -O2),
lwasm (c_of_ocaml prog.bc -o prog.wasm, run by a runner linked by ocaml-emcc).

Environment: BENCH_ROOT (work directory), BENCH_SWITCH (an OCaml 5 switch with flambda),
C_OF_OCAML, OCAML_EMCC (an ocaml-emcc command for that switch), NODE, BENCH_CPU.
"""
import argparse, glob, hashlib, json, math, os, platform, random, re, shutil, statistics
import signal, subprocess, sys, time
from pathlib import Path

import suite

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent
ROOT = Path(os.environ.get("BENCH_ROOT", "~/lwasm-work/bench")).expanduser()
SRC, BUILD, RUN, RESULTS = ROOT / "src", ROOT / "build", ROOT / "run", ROOT / "results"
SWITCH = os.environ.get("BENCH_SWITCH", "llvm-flambda")
C_OF_OCAML = os.environ.get("C_OF_OCAML", "c_of_ocaml")
OCAML_EMCC = os.environ.get("OCAML_EMCC", "ocaml-emcc")
NODE = os.environ.get("NODE", "node")
VARIANTS = ("flambda", "emcc", "lwasm")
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
DLL_PACKAGES = {"unixbyt": "unix", "camlstrbyt": "str", "zarith": "zarith", "nums": "num",
                "threads": "threads.posix", "lwt_unix_stubs": "lwt.unix",
                "camlzip": "camlzip", "camlpdf_stubs": "camlpdf", "bigstringaf_stubs": "bigstringaf",
                "base_stubs": "base", "base_internalhash_types_stubs": "base",
                "ocaml_intrinsics_kernel_stubs": "ocaml_intrinsics_kernel",
                "camlruntime_eventsbyt": "runtime_events"}
JOBS = os.environ.get("JOBS", "4")
_env = None


def env():
    global _env
    if _env is None:
        out = subprocess.run(["opam", "env", f"--switch={SWITCH}", "--set-switch", "--sexp"],
                             capture_output=True, text=True, check=True).stdout
        e = dict(os.environ)
        for k, v in re.findall(r'\(\s*"([^"]+)"\s+"((?:[^"\\]|\\.)*)"\s*\)', out):
            e[k] = v.replace('\\"', '"').replace("\\\\", "\\")
        e.pop("OCAMLPARAM", None)
        if os.environ.get("OCAMLPATH"):
            e["OCAMLPATH"] = os.environ["OCAMLPATH"]
            stublibs = [str(Path(p) / "stublibs") for p in e["OCAMLPATH"].split(":")]
            e["CAML_LD_LIBRARY_PATH"] = ":".join(stublibs + [e.get("CAML_LD_LIBRARY_PATH", "")])
        def query(*cmd):
            return subprocess.run(cmd, capture_output=True, text=True, check=True,
                                  env=e).stdout.strip()

        # the wasm programs do not find these relative to their executable
        e["OCAMLLIB"] = query("ocamlfind", "ocamlc", "-where")
        e["OCAMLFIND_CONF"] = query("ocamlfind", "printconf", "conf")
        _env = e
    return dict(_env)


def prefix():
    return Path(env()["OPAM_SWITCH_PREFIX"])


def sh(cmd, cwd=None, e=None, log=None, timeout=None):
    r = subprocess.run([str(c) for c in cmd], cwd=cwd, env=e or env(), capture_output=True,
                       text=True, timeout=timeout)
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


def fetch():
    SRC.mkdir(parents=True, exist_ok=True)
    sm = SRC / "sandmark"
    if not sm.exists():
        sh(["git", "clone", "-q", "https://github.com/ocaml-bench/sandmark.git", sm])
    sh(["git", "checkout", "-q", SANDMARK_COMMIT], cwd=sm)
    for name, pkg in OPAM_SOURCES.items():
        if not (SRC / name).exists():
            sh(["opam", "source", f"--switch={SWITCH}", pkg, "--dir", SRC / name])
            print("fetched", pkg, flush=True)
    cb = SRC / "camlboy"
    if not cb.exists():
        shutil.copytree(Path(os.environ.get("CAMLBOY_SRC", "~/llvm-work/bench/ext/camlboy"))
                        .expanduser(), cb)


# build

def project_dir(project):
    return BUILD / "proj" / project


def prepare_project(project):
    d = project_dir(project)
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
        sh(cmd, cwd=d)
    return d


def build_project(project, exes, log):
    d = prepare_project(project)
    e = env()
    e["OCAMLPARAM"] = "_,O3=1"
    targets = [f"./{x}.exe" for x in exes] + [f"./{x}.bc" for x in exes]
    try:
        sh(["dune", "build", "--profile", "release", "--root", ".", "-j", JOBS, *targets], cwd=d,
           e=e, log=log)
    except RuntimeError:
        print(f"errors while building {project}, see {log}", flush=True)


def native_path(b):
    if b.project == "micro":
        return BUILD / "micro" / b.exe / f"{b.exe}.exe"
    if b.project == "switch":
        return prefix() / "bin" / f"{b.exe}.opt"
    return project_dir(b.project) / "_build/default" / f"{b.exe}.exe"


def bc_path(b):
    if b.project == "micro":
        return BUILD / "micro" / b.exe / f"{b.exe}.bc"
    if b.project == "switch":
        return prefix() / "bin" / f"{b.exe}.byte"
    return project_dir(b.project) / "_build/default" / f"{b.exe}.bc"


def wasm_dir(b):
    return BUILD / "wasm" / b.project / b.exe


def launcher(b, variant):
    return wasm_dir(b) / f"{variant}.sh"


def exe_path(b, variant):
    return native_path(b) if variant == REF else launcher(b, variant)


def build_micro(b):
    d = BUILD / "micro" / b.exe
    d.mkdir(parents=True, exist_ok=True)
    src = HERE / "micro" / f"{b.exe}.ml"
    if not src.exists():
        src = REPO / "benchmarks/sources/ml" / f"{b.exe}.ml"
    copy(src, d / f"{b.exe}.ml")
    pkg = ["-package", ",".join(b.packages), "-linkpkg"] if b.packages else []
    sh(["ocamlfind", "ocamlopt", "-O3", "-w", "-a", *pkg, f"{b.exe}.ml", "-o", f"{b.exe}.exe"], d)
    sh(["ocamlfind", "ocamlc", "-g", "-w", "-a", *pkg, f"{b.exe}.ml", "-o", f"{b.exe}.bc"], d)


def dlls(bc):
    out = sh(["ocamlobjinfo", bc]).stdout
    m = re.search(r"^Used DLLs:\n((?:\t.*\n)*)", out, re.M)
    names = re.findall(r"dll([\w.-]+)", m.group(1)) if m else []
    return [n[:-3] if n.endswith(".so") else n for n in names]


def wasm_primitives(wasm):
    """The C primitives of a module compiled by c_of_ocaml, with their arity
    (its section lwasm.primitives)."""
    data = Path(wasm).read_bytes()

    def uleb(i):
        r = shift = 0
        while True:
            b = data[i]
            i += 1
            r |= (b & 0x7f) << shift
            shift += 7
            if b < 0x80:
                return r, i

    i = 8
    while i < len(data):
        sid = data[i]
        size, i = uleb(i + 1)
        end = i + size
        if sid == 0:
            n, j = uleb(i)
            if data[j:j + n] == b"lwasm.primitives":
                return [(l.split()[0], int(l.split()[1]))
                        for l in data[j + n:end].decode().splitlines() if l]
        i = end
    return []


def primitives_ml(prims):
    """OCaml code calling the primitives, for the runner to link and export them."""
    lines = []
    for k, (name, arity) in enumerate(prims):
        if arity < 1:
            continue
        ty = " -> ".join([f"'a{a}" for a in range(arity)] + ["'r"])
        names = f'"{name}"' + (f' "{name}"' if arity > 5 else "")
        lines.append(f"external p{k} : {ty} = {names}")
    calls = [f"ignore (p{k}{' (Obj.magic 0)' * arity})"
             for k, (_, arity) in enumerate(prims) if arity >= 1]
    lines.append("let () = if Array.length Sys.argv < 0 then begin")
    lines.extend(f"  {c};" for c in calls)
    lines.append("  () end")
    return "\n".join(lines) + "\n"


def stub_libs(b):
    """The wasm static libraries of the C stubs of the project itself."""
    if not b.stubs:
        return []
    d = wasm_dir(b)
    d.mkdir(parents=True, exist_ok=True)
    names = [n for n in dlls(bc_path(b)) if n not in DLL_PACKAGES]
    lib = d / f"lib{names[0] if names else 'stubs'}.a"
    cflags = sh([*OCAML_EMCC.split(), "env", "--cflags"]).stdout.split()
    objs = []
    for c in b.stubs:
        o = d / (Path(c).stem + ".o")
        sh(["emcc", *cflags, "-O2", "-c", project_dir(b.project) / c, "-o", o])
        objs.append(o)
    if lib.exists():
        lib.unlink()
    sh(["emar", "rcs", lib, *objs])
    return [lib]


def runner(b, libs, wasm):
    """A host for the program, which provides the C primitives that it uses."""
    packages = sorted({DLL_PACKAGES[n] for n in dlls(bc_path(b)) if n in DLL_PACKAGES})
    missing = [n for n in dlls(bc_path(b)) if n not in DLL_PACKAGES]
    if missing and not libs:
        raise RuntimeError(f"no package for the stub libraries {missing}")
    prims_ml = primitives_ml(wasm_primitives(wasm))
    key = hashlib.sha256(json.dumps([packages, [str(l) for l in libs], prims_ml,
                                     (HERE / "runner.ml").read_text()]).encode()).hexdigest()[:12]
    d = BUILD / "runners" / key
    js = d / "runner.js"
    if js.exists():
        return js
    d.mkdir(parents=True, exist_ok=True)
    copy(HERE / "runner.ml", d)
    (d / "prims.ml").write_text(prims_ml)
    own = []
    for n in missing:
        so = next(project_dir(b.project).glob(f"_build/**/dll{n}.so"), None)
        if so:
            own += ["-I", str(so.parent), "-dllib", f"-l{n}"]
    sh(["ocamlfind", "ocamlc", "-package", ",".join(["ocaml-emcc.dynlink", *packages]),
        "-linkpkg", "-linkall", "-w", "-a", *own, "prims.ml", "runner.ml", "-o", "runner.bc"], d)
    extra = [x for l in libs for x in ("-L", l.parent, "-l", l)]
    sh([*OCAML_EMCC.split(), "link", "runner.bc", "-o", "runner.js", "--node-fs", *extra], d,
       log=d / "link.log")
    return js


def write_launcher(path, cmd, extra_env=""):
    path.write_text(f"#!/bin/sh\n{extra_env}exec {cmd} \"$@\"\n")
    path.chmod(0o755)


def build_wasm(b, variants, record):
    d = wasm_dir(b)
    d.mkdir(parents=True, exist_ok=True)
    bc = bc_path(b)
    libs = stub_libs(b)
    extra = [x for l in libs for x in ("-L", l.parent, "-l", l)]
    if "emcc" in variants:
        t = time.perf_counter()
        sh([*OCAML_EMCC.split(), "link", bc, "-o", d / "emcc/prog.js", "--node-fs", *extra], d,
           log=d / "emcc.log", timeout=7200)
        record(b, "emcc", time.perf_counter() - t, d / "emcc/prog.wasm")
        write_launcher(launcher(b, "emcc"), f"{NODE} {d / 'emcc/prog.js'}")
    if "lwasm" in variants:
        t = time.perf_counter()
        sh([C_OF_OCAML, bc, "-o", d / "prog.wasm"], d, log=d / "lwasm.log", timeout=3600)
        record(b, "lwasm", time.perf_counter() - t, d / "prog.wasm")
        js = runner(b, libs, d / "prog.wasm")
        write_launcher(launcher(b, "lwasm"), f"{NODE} {js}",
                       f"LWASM_PROGRAM={d / 'prog.wasm'} export LWASM_PROGRAM\n")


def make_inputs():
    d = BUILD / "inputs"
    d.mkdir(parents=True, exist_ok=True)
    with open(d / "big.ml", "w") as f:
        for m in suite.MICRO:
            p = HERE / "micro" / f"{m}.ml"
            if not p.exists():
                p = REPO / "benchmarks/sources/ml" / f"{m}.ml"
            if m in suite.MICRO_PACKAGES:
                continue
            f.write(f"module M_{m} = struct\n{p.read_text()}\nend\n\n")
    copy(prefix() / "bin" / "ocamlc.byte", d / "ocamlc.byte")
    for f in (SRC / "camlboy").glob("*.gb"):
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
    for f in (prefix() / "lib/ocaml").glob("stdlib__*.cmti"):
        copy(f, cmti / f.name)
    fasta = project_dir("sandmark") / "_build/default/benchmarks/benchmarksgame/fasta3.exe"
    if fasta.exists() and not (d / "fasta5M.txt").exists():
        with open(d / "fasta5M.txt", "w") as f:
            subprocess.run([fasta, "5_000_000"], stdout=f, check=True)


def build(benches, variants, native):
    BUILD.mkdir(parents=True, exist_ok=True)
    records = BUILD / "builds.jsonl"

    def record(b, variant, seconds, out):
        with open(records, "a") as f:
            f.write(json.dumps(dict(bench=b.name, project=b.project, exe=b.exe, variant=variant,
                                    seconds=seconds, size=out.stat().st_size,
                                    time=time.time())) + "\n")

    def fail(what, e):
        print(f"FAILED {what}: {str(e)[-1500:]}", flush=True)

    if native:
        projects = {}
        for b in benches:
            if b.project not in ("micro", "switch"):
                projects.setdefault(b.project, set()).add(b.exe)
        (BUILD / "logs").mkdir(exist_ok=True)
        for p, exes in projects.items():
            t = time.perf_counter()
            build_project(p, sorted(exes), BUILD / "logs" / f"{p}.log")
            print(f"built {p} in {time.perf_counter() - t:.0f}s", flush=True)
        for b in benches:
            if b.project == "micro":
                try:
                    build_micro(b)
                except Exception as e:
                    fail(b.name, e)
        make_inputs()
    done = set()
    for b in benches:
        key = (b.project, b.exe)
        if key in done:
            continue
        done.add(key)
        if not bc_path(b).exists():
            print(f"FAILED {b.name}: no bytecode", flush=True)
            continue
        for v in variants:
            if v == REF:
                continue
            try:
                build_wasm(b, [v], record)
                print(f"built {b.project}/{b.exe} ({v})", flush=True)
            except Exception as e:
                fail(f"{b.name} ({v})", e)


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


def run_one(b, variant, cpu, timeout):
    tmp = RUN / b.name / variant
    if tmp.exists():
        shutil.rmtree(tmp)
    tmp.mkdir(parents=True)
    for name, target in b.links.items():
        (tmp / name).symlink_to(target.format(src=SRC, build=BUILD))
    exe = exe_path(b, variant)
    prog = ["sh", BUILD / "inputs" / b.script, exe] if b.script else [exe]
    cmd = [BUILD / "pmcrun", "-c", cpu, "-o", tmp / "stdout", "-m", tmp / "metrics.json",
           "--", *prog, *expand(b.args, tmp)]
    e = env()
    e["OCAMLRUNPARAM"] = os.environ.get("BENCH_OCAMLRUNPARAM", "")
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


def git_rev():
    try:
        return sh(["git", "describe", "--always", "--dirty"], cwd=REPO).stdout.strip()
    except Exception:
        return os.environ.get("BENCH_REV")


def run(benches, variants, runs, out, timeout):
    cpu = os.environ.get("BENCH_CPU", "3")
    RESULTS.mkdir(parents=True, exist_ok=True)
    node = subprocess.run([NODE, "--version"], capture_output=True, text=True).stdout.strip()
    meta = dict(meta=True, date=time.strftime("%Y-%m-%d %H:%M:%S"), host=platform.node(),
                cpu=next((l.split(":", 1)[1].strip() for l in open("/proc/cpuinfo")
                          if l.startswith("model name")), None),
                repo=git_rev(), node=node, switch=SWITCH, runs=runs)
    todo = [(b, v) for b in benches for v in variants if exe_path(b, v).exists()]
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
                if REF in vs:
                    vs.remove(REF)
                    vs.insert(0, REF)
                for v in vs:
                    m = run_one(b, v, cpu, timeout)
                    if v == REF and b.name not in ref:
                        ref[b.name] = m["digest"]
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
            samples.setdefault(r["bench"], {"group": r["group"]}).setdefault(
                r["variant"], []).append(r)
    return meta, samples


def med(rs, key):
    xs = [r[key] for r in rs if r.get("ok") and r.get(key) is not None]
    return statistics.median(xs) if xs else None


def gmean(xs):
    xs = [x for x in xs if x]
    return math.exp(sum(map(math.log, xs)) / len(xs)) if xs else float("nan")


def report(files, metric):
    meta, samples = load(files)
    others = [v for v in VARIANTS if v != REF]
    startup = {v: med(rs, metric) for v, rs in samples.pop("empty", {}).items() if v != "group"}
    rows = []
    for name, d in samples.items():
        row = dict(bench=name, group=d["group"], ref=med(d.get(REF, []), metric))
        for v in others:
            rs = d.get(v, [])
            row[v] = med(rs, metric)
            row[v + "_ok"] = bool(rs) and all(r.get("ok") for r in rs)
            row[v + "_status"] = next((r.get("status") for r in rs if not r.get("ok")), None)
            row[v + "_ratio"] = row[v] / row["ref"] if row[v] and row["ref"] else None
        rows.append(row)

    def net(r, v):
        x, s = r.get(v if v != REF else "ref"), startup.get(v)
        return x - s if x is not None and s is not None and x > s else None
    print("# c_of_ocaml's wasm backend vs ocamlopt\n")
    if meta:
        print(f"{meta['date']}, {meta['cpu']}, repository {meta['repo']}, node {meta['node']}, "
              f"switch {meta['switch']}; metric: {metric} (median); ratio to flambda -O3, "
              f"< 1 = faster.\n")
    if startup:
        print("Startup (empty program): "
              + ", ".join(f"{v} {startup[v]:.3f} s" for v in VARIANTS if v in startup)
              + "; the net columns subtract it.\n")

    def f(x, p=2):
        return f"{x:.{p}f}" if x is not None else "–"

    summary = []
    for g in ["micro", "sandmark", "app"]:
        rs = sorted((r for r in rows if r["group"] == g), key=lambda r: r["bench"])
        if not rs:
            continue
        print(f"\n## {g}\n")
        print("| benchmark | flambda (s) | " + " | ".join(f"{v}/flambda" for v in others)
              + " | lwasm/emcc | net lwasm/flambda | net lwasm/emcc |")
        print("|---|---:|" + "---:|" * (len(others) + 3))
        for r in rs:
            cells = []
            for v in others:
                if not r[v + "_ok"] and r[v + "_status"] is not None:
                    cells.append(f"FAIL ({r[v + '_status']})")
                else:
                    cells.append(f(r[v + "_ratio"]))
            le = (r["lwasm"] / r["emcc"] if r.get("lwasm") and r.get("emcc")
                  and r["lwasm_ok"] and r["emcc_ok"] else None)
            nl, nf, ne = net(r, "lwasm"), net(r, REF), net(r, "emcc")
            nlf = nl / nf if nl and nf and r["lwasm_ok"] else None
            nle = nl / ne if nl and ne and le else None
            print(f"| {r['bench']} | {f(r['ref'], 3)} | " + " | ".join(cells)
                  + f" | {f(le)} | {f(nlf)} | {f(nle)} |")
        ok = [r for r in rs if all(r[v + "_ok"] and r[v + "_ratio"] for v in others)]
        means = {v: gmean([r[v + "_ratio"] for r in ok]) for v in others}
        summary.append((g, len(ok), means))
        print(f"\nGeometric means over {len(ok)}: "
              + ", ".join(f"{v}/flambda {means[v]:.2f}" for v in others))
    print("\n## Summary\n")
    print("| group | n | " + " | ".join(f"{v}/flambda" for v in others) + " |")
    print("|---|---:|" + "---:|" * len(others))
    for g, n, means in summary:
        print(f"| {g} | {n} | " + " | ".join(f"{means[v]:.2f}" for v in others) + " |")
    fails = sorted(r["bench"] for r in rows if not r["lwasm_ok"])
    if fails:
        print(f"\nFailed or wrong output with lwasm: {', '.join(fails)}")
    builds = BUILD / "builds.jsonl"
    if builds.exists():
        last = {}
        for line in open(builds):
            r = json.loads(line)
            last[(r["bench"], r["variant"])] = r
        print("\n## Size and compile time\n")
        print("| benchmark | emcc size (KiB) | lwasm size (KiB) | emcc link (s) | lwasm compile (s) |")
        print("|---|---:|---:|---:|---:|")
        for name in sorted({k[0] for k in last}):
            e, l = last.get((name, "emcc")), last.get((name, "lwasm"))
            if e and l:
                print(f"| {name} | {e['size'] // 1024} | {l['size'] // 1024} | "
                      f"{e['seconds']:.1f} | {l['seconds']:.2f} |")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("action", choices=["fetch", "build", "run", "report", "list"])
    ap.add_argument("files", nargs="*")
    ap.add_argument("--only", help="comma separated benchmark names, projects or groups")
    ap.add_argument("--skip", help="comma separated benchmark names, projects or groups")
    ap.add_argument("--variants", default=",".join(VARIANTS))
    ap.add_argument("--no-native", action="store_true", help="build the wasm variants only")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--timeout", type=float, default=600)
    ap.add_argument("--out")
    ap.add_argument("--metric", default="wall")
    a = ap.parse_args()
    benches = suite.all_benches()
    if a.only:
        keep = set(a.only.split(","))
        benches = [b for b in benches if b.name in keep or b.group in keep or b.project in keep]
    if a.skip:
        drop = set(a.skip.split(","))
        benches = [b for b in benches
                   if not (b.name in drop or b.group in drop or b.project in drop)]
    variants = a.variants.split(",")
    if a.action == "list":
        for b in benches:
            print(b.group, b.name, b.project, b.exe, " ".join(b.args))
    elif a.action == "fetch":
        fetch()
    elif a.action == "build":
        BUILD.mkdir(parents=True, exist_ok=True)
        sh(["cc", "-O2", "-o", BUILD / "pmcrun", HERE / "pmcrun.c"])
        build(benches, variants, not a.no_native)
    elif a.action == "run":
        out = a.out or RESULTS / time.strftime("%Y%m%d-%H%M%S.jsonl")
        print("results in", out, flush=True)
        run(benches, variants, a.runs, out, a.timeout)
    else:
        report(a.files, a.metric)


if __name__ == "__main__":
    main()
