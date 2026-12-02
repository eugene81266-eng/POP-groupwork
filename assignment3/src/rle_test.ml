open Rle

(* helper for the tests only: expands runs back into a row *)
let decode runs = List.concat_map (fun (n, p) -> List.init n (fun _ -> p)) runs

(* 1. one test per clause of the specification*)

(*every count is at least 1 *)
let counts_positive runs = List.for_all (fun (n, _) -> n >= 1) runs

(* runs are maximal: two neighbouring runs never have the same pixel *)
let runs_maximal runs =
  let rec ok = function
    | (_, a) :: ((_, b) :: _ as rest) -> a <> b && ok rest
    | _ -> true
  in
  ok runs

(* the counts add up to the length of the row *)
let total_matches row runs =
  List.fold_left (fun sum (n, _) -> sum + n) 0 runs = List.length row

(* order is preserved: expanding the runs gives back the original row *)
let round_trip row runs = decode runs = row

let check_spec row =
  let runs = rle_encode row in
  counts_positive runs && runs_maximal runs
  && total_matches row runs && round_trip row runs

(*2. concrete black-and-white rows, including edge cases*)

let cases : (string * pixel list * (int * pixel) list) list =
  [ ("example from the task",
     [White; White; White; Black; Black; White; Black; Black; Black; Black],
     [(3, White); (2, Black); (1, White); (4, Black)]);
    ("empty row", [], []);
    ("single black pixel", [Black], [(1, Black)]);
    ("all white", [White; White; White], [(3, White)]);
    ("all black", [Black; Black], [(2, Black)]);
    ("alternating", [Black; White; Black],
     [(1, Black); (1, White); (1, Black)]);
    ("starts and ends with black", [Black; White; White; Black],
     [(1, Black); (2, White); (1, Black)]) ]

(*3. a whole image is a list of rows*)

let image =
  [ [White; White; Black]; [Black; Black; Black]; [] ]

let () =
  let failed = ref 0 in
  let report name ok =
    if not ok then incr failed;
    Printf.printf "%s: %s\n" (if ok then "PASS" else "FAIL") name
  in
  List.iter
    (fun (name, row, expected) ->
       report name (rle_encode row = expected && check_spec row))
    cases;
  report "whole image"
    (List.map rle_encode image
     = [[(2, White); (1, Black)]; [(3, Black)]; []]);
  if !failed > 0 then exit 1