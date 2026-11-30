type pixel = Black | White

let row = [White; White; White; Black; Black; White; Black; Black; Black; Black]

let rle_encode (row : 'a list) : (int * 'a) list =
  List.fold_right
    (
      fun x acc ->
        match acc with
        | (count, pixel) :: rest when x = pixel -> (count + 1, pixel) :: rest
        | _ -> (1, x) :: acc
    )
    row []

(* 

val rle_encode : 'a list -> (int * 'a) list

//Short description here//

val rle_decode : (int * 'a) list -> 'a list

//Short description here//

*)