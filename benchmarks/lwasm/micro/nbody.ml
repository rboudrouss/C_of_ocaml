type body =
  { mutable x : float
  ; mutable y : float
  ; mutable z : float
  ; mutable vx : float
  ; mutable vy : float
  ; mutable vz : float
  ; mass : float
  }

let pi = 3.141592653589793

let solar_mass = 4. *. pi *. pi

let days_per_year = 365.24

let advance bodies dt =
  let n = Array.length bodies - 1 in
  for i = 0 to n do
    let b = bodies.(i) in
    for j = i + 1 to n do
      let b' = bodies.(j) in
      let dx = b.x -. b'.x and dy = b.y -. b'.y and dz = b.z -. b'.z in
      let dist2 = (dx *. dx) +. (dy *. dy) +. (dz *. dz) in
      let mag = dt /. (dist2 *. sqrt dist2) in
      b.vx <- b.vx -. (dx *. b'.mass *. mag);
      b.vy <- b.vy -. (dy *. b'.mass *. mag);
      b.vz <- b.vz -. (dz *. b'.mass *. mag);
      b'.vx <- b'.vx +. (dx *. b.mass *. mag);
      b'.vy <- b'.vy +. (dy *. b.mass *. mag);
      b'.vz <- b'.vz +. (dz *. b.mass *. mag)
    done
  done;
  for i = 0 to n do
    let b = bodies.(i) in
    b.x <- b.x +. (dt *. b.vx);
    b.y <- b.y +. (dt *. b.vy);
    b.z <- b.z +. (dt *. b.vz)
  done

let energy bodies =
  let e = ref 0. in
  for i = 0 to Array.length bodies - 1 do
    let b = bodies.(i) in
    e := !e +. (0.5 *. b.mass *. ((b.vx *. b.vx) +. (b.vy *. b.vy) +. (b.vz *. b.vz)));
    for j = i + 1 to Array.length bodies - 1 do
      let b' = bodies.(j) in
      let dx = b.x -. b'.x and dy = b.y -. b'.y and dz = b.z -. b'.z in
      e := !e -. (b.mass *. b'.mass /. sqrt ((dx *. dx) +. (dy *. dy) +. (dz *. dz)))
    done
  done;
  !e

let bodies =
  [| { x = 0.; y = 0.; z = 0.; vx = 0.; vy = 0.; vz = 0.; mass = solar_mass }
   ; { x = 4.84143144246472090e+00
     ; y = -1.16032004402742839e+00
     ; z = -1.03622044471123109e-01
     ; vx = 1.66007664274403694e-03 *. days_per_year
     ; vy = 7.69901118419740425e-03 *. days_per_year
     ; vz = -6.90460016972063023e-05 *. days_per_year
     ; mass = 9.54791938424326609e-04 *. solar_mass
     }
   ; { x = 8.34336671824457987e+00
     ; y = 4.12479856412430479e+00
     ; z = -4.03523417114321381e-01
     ; vx = -2.76742510726862411e-03 *. days_per_year
     ; vy = 4.99852801234917238e-03 *. days_per_year
     ; vz = 2.30417297573763929e-05 *. days_per_year
     ; mass = 2.85885980666130812e-04 *. solar_mass
     }
  |]

let () =
  let n = 20_000_000 in
  Printf.printf "%.9f\n" (energy bodies);
  for _ = 1 to n do
    advance bodies 0.01
  done;
  Printf.printf "%.9f\n" (energy bodies)
