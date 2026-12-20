from dataclasses import dataclass, field


@dataclass
class Bench:
    name: str
    group: str
    project: str
    exe: str
    args: list = field(default_factory=list)
    stdin: str = None
    outputs: list = field(default_factory=list)
    check: bool = True
    cpus: int = 1
    script: str = None
    normalize: list = field(default_factory=list)
    links: dict = field(default_factory=dict)
    status: int = 0
    variants: tuple = ("flambda", "vanilla", "llvm")
    packages: tuple = ()
    cclibs: tuple = ()
    # Why llvm_of_ocaml does not run the same computation, if so
    incomparable: str = None


MICRO = [
    "alloc_list", "almabench", "bdd", "bigarrays", "binary_trees", "boyer", "boyer_no_exc",
    "closures", "effects", "effects_count", "effects_fibers", "effects_nested",
    "effects_shallow", "exn_deep", "exn_local", "exn_notfound", "fannkuch_redux",
    "fannkuch_redux_2", "fasta_knucleotide", "fft", "fib", "gc_major", "hamming",
    "hashtbl_poly", "int64", "json", "kb", "kb_no_exc", "loop", "mandelbrot", "map_string",
    "matmul", "nbody", "nucleic", "objects", "pidigits", "printf_buffer", "quicksort",
    "raytrace", "soli", "sort_compare", "spectralnorm", "splay", "takc", "taku", "try_noraise",
]
MICRO_PACKAGES = {"pidigits": ("zarith",), "json": ("yojson",)}
MICRO_CCLIBS = {"pidigits": ("-lgmp",)}
MICRO_INCOMPARABLE = {"loop": "an empty loop, which LLVM removes"}


def micro():
    return [Bench(m, "micro", "micro", m, packages=MICRO_PACKAGES.get(m, ()),
                  cclibs=MICRO_CCLIBS.get(m, ()), incomparable=MICRO_INCOMPARABLE.get(m))
            for m in MICRO]


OPAQUE = "Sys.opaque_identity is lost in the bytecode: the work is dead code"


def sm(name, exe, *args, group="sandmark", **kw):
    return Bench(name, group, "sandmark", "benchmarks/" + exe, list(args), **kw)


FASTA = "{build}/inputs/fasta5M.txt"

SANDMARK = [
    sm("binarytrees5", "benchmarksgame/binarytrees5", "20"),
    sm("fannkuchredux", "benchmarksgame/fannkuchredux", "11"),
    sm("fasta3", "benchmarksgame/fasta3", "5_000_000"),
    sm("fasta6", "benchmarksgame/fasta6", "5_000_000"),
    sm("knucleotide", "benchmarksgame/knucleotide", links={"input25000000.txt": FASTA}),
    sm("knucleotide3", "benchmarksgame/knucleotide3", links={"input25000000.txt": FASTA}),
    sm("mandelbrot6", "benchmarksgame/mandelbrot6", "5_600"),
    sm("nbody_bg", "benchmarksgame/nbody", "25_000_000"),
    sm("pidigits5", "benchmarksgame/pidigits5", "7_000"),
    sm("regexredux2", "benchmarksgame/regexredux2", links={"input5000000.txt": FASTA}),
    sm("revcomp2", "benchmarksgame/revcomp2", links={"input25000000.txt": FASTA}),
    sm("spectralnorm2", "benchmarksgame/spectralnorm2", "3_000"),
    sm("LU_decomposition", "multicore-numerical/LU_decomposition", "1024"),
    sm("floyd_warshall", "multicore-numerical/floyd_warshall", "512"),
    sm("game_of_life", "multicore-numerical/game_of_life", "256", "512"),
    sm("evolutionary_algorithm", "multicore-numerical/evolutionary_algorithm", "500", "10000",
       normalize=[r"fittest: [\d.]+"]),
    sm("nqueens", "multicore-numerical/nqueens", "13"),
    sm("mergesort", "multicore-numerical/mergesort", "8388608"),
    sm("matrix_multiplication", "multicore-numerical/matrix_multiplication", "768"),
    sm("quicksort_mc", "multicore-numerical/quicksort", "4000000"),
    sm("ydump", "yojson/ydump", "-c", "{src}/sandmark/benchmarks/yojson/sample.json"),
    sm("sequence_cps", "sequence/sequence_cps", "50000"),
    sm("thread_ring_lwt_mvar", "thread-lwt/thread_ring_lwt_mvar", "20_000"),
    sm("thread_ring_lwt_stream", "thread-lwt/thread_ring_lwt_stream", "6_000"),
    sm("chameneos_lwt", "chameneos/chameneos_redux_lwt", "600000"),
    sm("valet_lwt", "valet/test_lwt", "50"),
    sm("bdd_sm", "bdd/bdd", "24"),
    sm("lexifi_g2pp", "lexifi-g2pp/main"),
    sm("kb_sm", "kb/kb"),
    sm("kb_no_exc_sm", "kb/kb_no_exc"),
    sm("zarith_fact", "zarith/zarith_fact", "40", "1_000_000"),
    sm("zarith_fib", "zarith/zarith_fib", "Z", "40"),
    sm("zarith_pi", "zarith/zarith_pi", "7_000"),
    sm("zarith_tak", "zarith/zarith_tak", "Z", "2500"),
    sm("stress", "simple-tests/stress", "100000", "50"),
    sm("capi_noalloc", "simple-tests/capi", "test_many_args_noalloc", "200_000_000"),
    sm("capi_few_noalloc", "simple-tests/capi", "test_few_args_noalloc", "200_000_000"),
    sm("capi_alloc", "simple-tests/capi", "test_few_args_alloc", "200_000_000"),
    sm("stacks_ints", "simple-tests/stacks", "100000", "ints-small"),
    sm("stacks_floats", "simple-tests/stacks", "20000", "floats-large"),
    sm("weakretain", "simple-tests/weakretain", "50", "10000000"),
    sm("lazylist", "simple-tests/lazylist", "100000", "100"),
    sm("lists_int", "simple-tests/lists", "int", "100000", incomparable=OPAQUE),
    sm("lists_string", "simple-tests/lists", "string", "100000", incomparable=OPAQUE),
    sm("lists_float_array", "simple-tests/lists", "float-array", "100000", incomparable=OPAQUE),
    sm("finalise", "simple-tests/finalise", "50"),
    sm("morestacks", "simple-tests/morestacks", "1_000", incomparable=OPAQUE),
    sm("alloc", "simple-tests/alloc", "200_000", incomparable=OPAQUE),
    sm("stack_push_pop", "stdlib/stack_bench", "stack_push_pop", "100000000"),
    sm("array_fold", "stdlib/array_bench", "array_fold", "1000", "1000000", incomparable=OPAQUE),
    sm("bytes_get", "stdlib/bytes_bench", "bytes_get", "100000000"),
    sm("bytes_concat", "stdlib/bytes_bench", "bytes_concat", "20000000"),
    sm("set_add_rem", "stdlib/set_bench", "set_add_rem", "4000000"),
    sm("hashtbl_find", "stdlib/hashtbl_bench", "hashtbl_find", "60000000"),
    sm("caml_hash_tuple", "stdlib/hashtbl_bench", "caml_hash_tuple", "100000",
       incomparable=OPAQUE),
    sm("string_split", "stdlib/string_bench", "string_split_on_char", "500000"),
    sm("string_compare", "stdlib/string_bench", "string_compare", "20000", incomparable=OPAQUE),
    sm("str_search_forward", "stdlib/str_bench", "str_search_forward", "5000000"),
    sm("compare_lists", "stdlib/pervasives_bench", "pervasives_compare_lists", "100000000"),
    sm("equal_strings", "stdlib/pervasives_bench", "pervasives_equal_strings", "20000000",
       incomparable=OPAQUE),
    sm("map_add", "stdlib/map_bench", "map_add", "1000000"),
    sm("big_array_int_rev", "stdlib/big_array_bench", "big_array_int_rev", "1024", "50000",
       incomparable=OPAQUE),
    sm("durand_kerner_aberth", "numerical-analysis/durand_kerner_aberth"),
    sm("fft_na", "numerical-analysis/fft"),
    sm("levinson_durbin", "numerical-analysis/levinson_durbin"),
    sm("crout_decomposition", "numerical-analysis/crout_decomposition"),
    sm("naive_multilayer", "numerical-analysis/naive_multilayer"),
    sm("qr_decomposition", "numerical-analysis/qr_decomposition"),
    sm("soli_sm", "soli/soli", "400"),
    sm("hamming_sm", "hamming/hamming", "1_000_000"),
    sm("zdd", "zdd/zdd", "{src}/sandmark/benchmarks/zdd/words.txt",
       normalize=[r"entries: \d+ bucket lengths: sum: \d+"]),
    sm("markbench", "markbench/markbench", "1", normalize=[r"[\d.]+ s/gc"],
       incomparable="the global it marks is dead code for js_of_ocaml"),
    sm("almabench_sm", "almabench/almabench"),
    sm("kronecker", "graph500seq/kronecker", "11", "10"),
    sm("binarytrees5_4d", "multicore-numerical/binarytrees5_multicore", "4", "20",
       group="parallel", cpus=4),
    sm("LU_decomposition_4d", "multicore-numerical/LU_decomposition_multicore", "4", "2048",
       group="parallel", cpus=4),
    sm("nbody_4d", "multicore-numerical/nbody_multicore", "4", "500", "2048",
       group="parallel", cpus=4),
    sm("game_of_life_4d", "multicore-numerical/game_of_life_multicore", "4", "128", "1024",
       group="parallel", cpus=4),
    sm("spectralnorm2_4d", "multicore-numerical/spectralnorm2_multicore", "4", "4000",
       group="parallel", cpus=4),
]

SANDMARK_DIRS = sorted({b.exe.split("/")[1] for b in SANDMARK})


def app(name, project, exe, *args, **kw):
    return Bench(name, "app", project, exe, list(args), **kw)


SM = "{src}/sandmark/benchmarks"

APPS = [
    app("ocamlc", "switch", "ocamlc", "-c", "-o", "out.cmo", "{build}/inputs/big.ml"),
    app("ocamlopt", "switch", "ocamlopt", "-S", "-c", "-o", "out.cmx",
        "{build}/inputs/big.ml"),
    app("menhir_sql", "menhir", "executable/stage2/main", "-v", "-t", "--base", "sql",
        f"{SM}/menhir/keywords.mly", f"{SM}/menhir/sql-parser.mly",
        outputs=["sql.ml", "sql.automaton"]),
    app("menhir_sysver", "menhir", "executable/stage2/main", "--table", "--base", "sysver",
        f"{SM}/menhir/sysver.mly", outputs=["sysver.ml"]),
    app("menhir_ocaml", "menhir", "executable/stage2/main", "--lalr", "--table", "--base",
        "ocaml", f"{SM}/menhir/ocaml.mly", outputs=["ocaml.ml"]),
    app("alt_ergo_fill", "alt-ergo", "src/bin/text/Main_text", f"{SM}/alt-ergo/fill.why",
        normalize=[r"\(\d+\.\d+\)", r"\(\d+ steps\)"]),
    app("alt_ergo_yyll", "alt-ergo", "src/bin/text/Main_text", f"{SM}/alt-ergo/yyll.why",
        normalize=[r"\(\d+\.\d+\)", r"\(\d+ steps\)"]),
    app("cpdf_blacktext", "cpdf", "cpdfcommandrun", "-blacktext", f"{SM}/cpdf/metro_geo.pdf",
        "-o", "/dev/null"),
    app("cpdf_squeeze", "cpdf", "cpdfcommandrun", "-squeeze",
        f"{SM}/cpdf/PDFReference16.pdf_toobig", "-o", "/dev/null"),
    app("ocamlformat", "ocamlformat", "bin/ocamlformat/ocamlformat", "--enable-outside-detected-project",
        "--profile=default", "--check", "{build}/inputs/ocamlformat/*.ml", status=1),
    app("odoc", "odoc", "src/odoc/bin/main", "{build}/inputs/odoc-cmti", script="odoc.sh"),
    app("js_of_ocaml", "js_of_ocaml", "compiler/bin-js_of_ocaml/js_of_ocaml", "--pretty",
        "{build}/inputs/ocamlc.byte", "-o", "ocamlc.js", outputs=["ocamlc.js"]),
    app("camlboy", "camlboy", "bench/bench", "{build}/inputs/tobu.gb", check=False),
    app("llvm_of_ocaml", "lloo", "compiler/bin-llvm_of_ocaml/llvm_of_ocaml",
        "{build}/inputs/camlboy.bc", "-o", "out.ll", outputs=["out.ll"],
        variants=("flambda", "llvm")),
]


def all_benches():
    return micro() + SANDMARK + APPS
