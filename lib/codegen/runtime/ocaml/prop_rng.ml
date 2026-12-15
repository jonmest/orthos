let make_rng seed =
  let s = ref (if seed = 0 then 0x9e3779b9 else seed) in
  fun () ->
    let x = !s in
    let x = x lxor (x lsl 13) in
    let x = x lxor (x lsr 17) in
    let x = x lxor (x lsl 5) in
    s := x;
    x land 0x3fffffff

let rand_int rng lo hi = lo + (rng () mod (hi - lo + 1))
let rand_str rng =
  let pool = [| ""; "a"; "b"; "x"; "id-1"; "id-2" |] in
  pool.(rng () mod Array.length pool)
