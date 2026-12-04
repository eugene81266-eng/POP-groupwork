module G = Graphics

type pixel = Black | White

let flip (p : pixel) : pixel = if p = Black then White else Black

(* replace_nth i x l is the list l with its i-th element replaced by x. *)
let rec replace_nth (i : int) (x : 'a) (l : 'a list) : 'a list =
  match l with
  | [] -> invalid_arg "replace_nth"
  | y :: rest -> if i = 0 then x :: rest else y :: replace_nth (i - 1) x rest

let width_of (rows : 'a list list) : int =
  match rows with [] -> 0 | r :: _ -> List.length r

(* '#' is a black pixel, any other character a white one. *)
let of_strings (lines : string list) : pixel list list =
  List.map
    (fun s -> List.init (String.length s) (fun i -> if s.[i] = '#' then Black else White))
    lines

let cell = 24 (* size of each square pixel cell on screen, in actual pixel *)
let margin = 20 (* distance from the border of the screen, in actual pixel *)

(* An image of w columns and h rows of pixel cells.
   Rows are numbered from 0 (top) to h - 1,
   columns from 0 (left) to w - 1. *)
class virtual image (w : int) (h : int) =
  object (self)
    initializer if w <= 0 || h <= 0 then invalid_arg "image: empty image"

    method width = w
    method height = h

    method virtual get : int -> int -> pixel
    method virtual set : int -> int -> pixel -> unit
    method virtual to_rows : pixel list list

    method to_string =
      String.concat ""
        (List.init h (fun r ->
             String.init w (fun c -> if self#get r c = Black then '#' else '.') ^ "\n"))

    (* Screen coordinates, i.e. lower-left corner of cell (r, c). *)
    method private screen_x (c : int) = margin + (c * cell)
    method private screen_y (r : int) = margin + ((h - 1 - r) * cell)

    (* The cell under the screen point (x, y), if any. *)
    method cell_at (x : int) (y : int) : (int * int) option =
      if x < margin || y < margin then None
      else
        let c = (x - margin) / cell and r = h - 1 - ((y - margin) / cell) in
        if c < w && r >= 0 then Some (r, c) else None

    method draw_cell (r : int) (c : int) (p : pixel) =
      G.set_color (if p = Black then G.black else G.white);
      G.fill_rect (self#screen_x c) (self#screen_y r) cell cell

    method toggle (r : int) (c : int) = self#set r c (flip (self#get r c))

    method draw =
      for r = 0 to h - 1 do
        for c = 0 to w - 1 do self#draw_cell r c (self#get r c) done
      done
  end

class raw_image (pixels : pixel list list) =
  object (self)
    inherit image (width_of pixels) (List.length pixels)
    val mutable rows = pixels

    initializer
      if List.exists (fun row -> List.length row <> self#width) rows then
        invalid_arg "raw_image: rows of different lengths"

    method get r c = List.nth (List.nth rows r) c
    method set r c p = rows <- replace_nth r (replace_nth c p (List.nth rows r)) rows
    method to_rows = rows
  end

let display (img : image) : unit =
  let win_w = max 460 ((img#width * cell) + (2 * margin))
  and win_h = (img#height * cell) + (2 * margin) + 50 in
  G.open_graph (Printf.sprintf " %dx%d" win_w win_h);
  G.set_window_title "Pixel cell image";
  G.auto_synchronize false;
  let redraw () =
    G.set_color (G.rgb 170 180 200);
    G.fill_rect 0 0 win_w win_h;
    img#draw;
    G.set_color G.black;
    G.synchronize ()
  in
  let rec loop () =
    redraw ();
    let st = G.wait_next_event [ G.Button_down; G.Key_pressed ] in
    if st.G.keypressed then begin
      match st.G.key with
      | 'q' -> ()
      | _ -> loop ()
    end
    else begin
      (match img#cell_at st.G.mouse_x st.G.mouse_y with
       | Some (r, c) -> img#toggle r c
       | None -> ());
      loop ()
    end
  in
  (try loop () with G.Graphic_failure _ -> ());
  print_string img#to_string;
  try G.close_graph () with G.Graphic_failure _ -> ()

let smiley =
  of_strings
    [ "................";
      ".....######.....";
      "...##......##...";
      "..#..........#..";
      "..#..##..##..#..";
      ".#...##..##...#.";
      ".#............#.";
      ".#............#.";
      ".#..#......#..#.";
      ".#...#....#...#.";
      "..#...####...#..";
      "..#..........#..";
      "...##......##...";
      ".....######.....";
      "................";
      "................" ]

class virtual pixel_counter (start_pixels : pixel list list) =
  object (self)
    inherit image (width_of start_pixels) (List.length start_pixels) as super
    val original_rows = start_pixels

    method private changed_count =
      List.fold_left2
        (fun total original_row current_row ->
           let differs = List.map2 (<>) original_row current_row in
           total + List.length (List.filter (fun is_different -> is_different) differs))
        0 original_rows self#to_rows

    method! draw =
      super#draw;
      G.set_color G.black;
      G.moveto margin (margin + (self#height * cell) + 12);
      G.draw_string (Printf.sprintf "Changed pixels: %d" self#changed_count)
  end

(* Encodes the pixels (is setup to take polymorphic input, copied from rle.ml) *)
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



    (* An image is stored as runs, e.g. "..###" is [(2, White); (3, Black)].
    Only get, set and to_rows is written here; everything else is inherited. *)
class rle_image (start_pixels : pixel list list) =
  object (self)
    inherit pixel_counter start_pixels
    (* One list of runs per row *)
    val mutable encoded_rows : (int * pixel) list list = List.map rle_encode start_pixels

    (* Finds the pixel by skipping whole runs until the column is inside one *)
    method private get row_index col_index =
      let rec find col runs =
        match runs with
        | [] -> invalid_arg "rle_image: get"
        | (run_length, run_pixel) :: _ when col < run_length -> run_pixel
        | (run_length, _) :: later_runs -> find (col - run_length) later_runs
      in
      find col_index (List.nth encoded_rows row_index)
    (* Rebuilds the row with the new pixel and encodes it again. *)
    method private set row_index col_index new_pixel =
      let new_row =
        List.init self#width (fun col ->
            if col = col_index then new_pixel else self#get row_index col)
      in
      encoded_rows <- replace_nth row_index (rle_encode new_row) encoded_rows
      
    (* Returns the imagine as a plain (pixel list) list, e.g [(2, White); (3, Black) turns to: [White; White; Black; Black; Black].
    It calls get for every cell instead of decoding the runs separately. *)
    method private to_rows =
      List.map rle_decode encoded_rows

  end

let () = display (new rle_image smiley)