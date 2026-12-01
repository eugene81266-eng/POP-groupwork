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


let rec rle_decode (code: (int*'a) list) : 'a list = 
  let lykke count color =
  let i = ref 0 in
  let initiate = ref [] in
  while !i < count do 
  initiate := color :: !initiate ;
  incr i; done; !initiate
in
match code with
| [] -> []
| (x,y) :: tl ->  lykke x y @ rle_decode tl

(* 

val rle_encode : 'a list -> (int * 'a) list

//Short description here//

val rle_decode : (int * 'a) list -> 'a list

//Short description here//

*)