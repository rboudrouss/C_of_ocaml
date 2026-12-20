const path = require('path');
const m = require(path.resolve(process.argv[2] || 'playground.js'));
m.postRun = [
  () => {
    const pg = m.lwasmPlayground;
    for (const src of [
      'let () = print_endline "hello from a plugin"',
      'let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)\nlet () = Printf.printf "fib 30 = %d\\n%!" (fib 30)',
      'let () = Printf.printf "%d\\n%!" (Snippet2.fib 20)',
      'let x : int = "type error"',
      'let () = failwith "boom"',
    ]) {
      const r = pg.run(src);
      console.log(JSON.stringify({ unit: r.unit, ok: r.ok, log: r.log, ocamlc: r.ocamlc, lwasm: r.lwasm, run: r.run, size: r.size }));
    }
  },
];
