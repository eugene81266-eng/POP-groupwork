open Rle

open Variance

let close a b = abs_float (a -. b) < 1e-9

let impls = [
  ("Encode", rle_encode);
]

(*(label, input, expected output); one entry per representative*)
let cases = [
  (*size partition*)
  ("Baseline", [White; White; White; Black; Black; White; Black; Black; Black; Black], [(3, White); (2, Black); (1, White); (4, Black)]);
  ("Empty", [], []);
  ("Only White", [White; White; White], [(3, White)]);
  ("Only Black", [Black; Black; Black], [(3, Black)]);

  (* Input valid type partition *)

  ("Integers", [1;-2;min_int;max_int], [(1, 1); (1, -2); (1, min_int); (1, 4611686018427387903)]);
  ("Floats", [1.2;-2.3;min_float;max_float], [(1, 1.2); (1, -2.3); (1, min_float); (1, max_float)])
  ("Chars", ['a';'b';'c';'d'], [(1, 'a'); (1, 'b'); (1, 'c'); (1, 'd')]);
  ("Strings", ["a";"b";"c";"d"], [(1, "a"); (1, "b"); (1, "c"); (1, "d")]);

]

let failures = ref 0

let () =
  List.iter (fun (name, f) ->
    let before = !failures in
    List.iter (fun (label, inp, exp) ->
      let got = f inp in
      if not (close got exp) then begin
        incr failures;
      end) cases;
    if !failures = before then Printf.printf "Passed [%s]\n" name) impls;
  if !failures > 0 then exit 1

