let read_lines filename =
  let f = open_in filename in
  let rec read () =
    try
      let (a :: b :: _) = input_line f |> String.split_on_char ',' in
      (int_of_string a, int_of_string b) :: read ()
    with End_of_file ->
      close_in f;
      []
  in
  read ()

let rec semi_product = function
  | [] -> []
  | a :: tl -> List.map (fun b -> (a, b)) tl @ semi_product tl

type point = int * int

let area ((a, b) : point) ((x, y) : point) : int =
  (abs (x - a) * abs (y - b)) + abs (x - a) + abs (y - b) + 1

let part_1 =
  read_lines "input" |> semi_product
  |> List.fold_left (fun max_area (a, b) -> max max_area (area a b)) 0

(* Part 2 *)

let print_maze maze =
  Array.iter
    (fun row ->
      Array.iter
        (fun cell -> if cell then print_char '#' else print_char '.')
        row;
      print_newline ())
    maze

let print_maze2 ht =
  (* Get the bounds of the maze *)
  let min_x, min_y, max_x, max_y =
    Hashtbl.fold
      (fun (x, y) _ (min_x, min_y, max_x, max_y) ->
        (min min_x x, min min_y y, max max_x x, max max_y y))
      ht
      (max_int, max_int, min_int, min_int)
  in

  (* Iterate over the rows and columns and print the maze *)
  for y = min_y to max_y do
    for x = min_x to max_x do
      (* Print '#' if (x, y) is in the hash table, otherwise print '.' *)
      if Hashtbl.mem ht (x, y) then print_char '#' else print_char '.'
    done;
    print_newline ()
  done

let rec fill_lines (matrix : bool array array) (points : point list) =
  match points with
  | [] -> ()
  | (x1, y1) :: (x2, y2) :: tl when y1 = y2 ->
      Array.fill matrix.(y1) (min x1 x2) (abs (x1 - x2)) true;
      fill_lines matrix ((x2, y2) :: tl)
  | (x1, y1) :: (x2, y2) :: tl when x1 = x2 ->
      for i = min y1 y2 to max y1 y2 do
        matrix.(i).(x1) <- true
      done;
      fill_lines matrix ((x2, y2) :: tl)
  | _ -> ()

let rec fill_lines2 (ht : (int * int, unit) Hashtbl.t)
    (points : (int * int) list) =
  match points with
  | [] -> ()
  | (x1, y1) :: (x2, y2) :: tl when y1 = y2 ->
      for x = min x1 x2 to max x1 x2 do
        Hashtbl.add ht (x, y1) ()
      done;
      fill_lines2 ht ((x2, y2) :: tl)
  | (x1, y1) :: (x2, y2) :: tl when x1 = x2 ->
      for y = min y1 y2 to max y1 y2 do
        Hashtbl.add ht (x1, y) ()
      done;
      fill_lines2 ht ((x2, y2) :: tl)
  | _ -> ()

(* Checks whether a point is inside or outside the polygon by casting two rays, one vertical above the point and one horizontal at the left of the point. *)
let is_inside matrix (x, y) =
  let count_x = ref 0 in
  for i = 0 to x - 1 do
    let previous = if i = 0 then false else matrix.(y).(i - 1) in
    count_x := !count_x + Bool.to_int (previous <> matrix.(y).(i))
  done;
  let count_y = ref 0 in
  for i = 0 to y - 1 do
    let previous = if i = 0 then false else matrix.(i - 1).(x) in
    count_y := !count_y + Bool.to_int (previous <> matrix.(i).(x))
  done;
  !count_x mod 2 = 1 && !count_y mod 2 = 1

let is_inside2 ht (x, y) =
  let count_x = ref 0 in
  for i = 0 to x - 1 do
    let previous = if i = 0 then false else Hashtbl.mem ht (i - 1, y) in
    count_x := !count_x + Bool.to_int ((not previous) && Hashtbl.mem ht (i, y))
  done;

  let count_y = ref 0 in
  for i = 0 to y - 1 do
    let previous = if i = 0 then false else Hashtbl.mem ht (x, i - 1) in
    count_y := !count_y + Bool.to_int ((not previous) && Hashtbl.mem ht (x, i))
  done;

  !count_x mod 2 = 1 && !count_y mod 2 = 1

let grid2 (points : (int * int) list) =
  let ((first_x, first_y) :: _) = points in
  let max_x, max_y =
    List.fold_left
      (fun (max_x, max_y) (x, y) -> (max max_x x, max max_y y))
      (first_x, first_y) points
  in

  print_endline "Generating hash table…";
  let ht = Hashtbl.create 1000 in

  print_endline "Filling lines…";
  fill_lines2 ht (points @ [ List.hd points ]);

  print_endline "Looking for a point inside…";
  let inside =
    List.concat_map
      (fun x -> List.map (fun y -> (x, y)) (List.init (max_y + 1) Fun.id))
      (List.init (max_x + 1) Fun.id)
    |> List.find (fun point -> is_inside2 ht point)
  in
  print_endline "FOUND !";

  (* Explore from `inside` *)
  let directions = [ (-1, 0); (1, 0); (0, -1); (0, 1) ] in
  let in_bounds (x, y) = x >= 0 && x <= max_x && y >= 0 && y <= max_y in

  let rec flood_fill (x, y) =
    if in_bounds (x, y) && not (Hashtbl.mem ht (x, y)) then (
      Hashtbl.add ht (x, y) ();
      List.iter (fun (dx, dy) -> flood_fill (x + dx, y + dy)) directions)
  in
  flood_fill inside;

  ht

let grid (points : point list) =
  let ((first_x, first_y) :: _) = points in
  let max_x, max_y =
    List.fold_left
      (fun (max_x, max_y) (x, y) -> (max max_x x, max max_y y))
      (first_x, first_y) points
  in
  print_endline "Generating matrix…";
  let matrix = Array.make_matrix (max_y + 1) (max_x + 1) false in
  print_endline "Filling lines…";
  fill_lines matrix (points @ [ List.hd points ]);
  print_endline "Looking for a point inside…";
  let inside =
    List.concat_map
      (fun x -> List.map (fun y -> (x, y)) (List.init max_y Fun.id))
      (List.init max_x Fun.id)
    |> List.find (fun point -> is_inside matrix point)
  in
  print_endline "FOUND !";
  (* Explore from `inside` *)
  let directions = [ (-1, 0); (1, 0); (0, -1); (0, 1) ] in
  let in_bounds (x, y) = x >= 0 && x <= max_x && y >= 0 && y <= max_y in
  let rec flood_fill (x, y) =
    Bool.to_int (in_bounds (x, y) && not matrix.(y).(x));
    if in_bounds (x, y) && not matrix.(y).(x) then (
      matrix.(y).(x) <- true;
      List.iter (fun (dx, dy) -> flood_fill (x + dx, y + dy)) directions)
  in
  flood_fill inside;
  matrix

let grid3 (points : (int * int) list) =
  let ((first_x, first_y) :: _) = points in
  let max_x, max_y, count =
    List.fold_left
      (fun (max_x, max_y, count) (x, y) ->
        (max max_x x, max max_y y, count + 1))
      (first_x, first_y, 0) points
  in

  print_endline "Generating hash table…";
  let ht = Hashtbl.create (10 * count) in

  print_endline "Filling lines…";
  fill_lines2 ht (points @ [ List.hd points ]);
  print_endline "Filled";
  ht

let is_rectangle_valid ht (x1, y1) (x2, y2) =
  let valid = ref true in
  for x = min x1 x2 to max x1 x2 do
    valid :=
      !valid
      && (Hashtbl.mem ht (x, y1) || is_inside2 ht (x, y1))
      && (Hashtbl.mem ht (x, y2) || is_inside2 ht (x, y2))
  done;
  for y = min y1 y2 to max y1 y2 do
    valid :=
      !valid
      && (Hashtbl.mem ht (x1, y) || is_inside2 ht (x1, y))
      && (Hashtbl.mem ht (x2, y) || is_inside2 ht (x2, y))
  done;
  !valid

let points = read_lines "input"
let matrix = grid3 points

(* let _ = print_maze2 matrix *)
let len = read_lines "input" |> semi_product |> List.length

let part_2 =
  read_lines "input" |> semi_product
  |> List.fold_left
       (fun (max_area, count) (a, b) ->
         (* Printf.printf "LOOP %d %d %d %d\n" (fst a) (snd a) (fst b) (snd b); *)
         (* if count mod 100 = 0 then ( *)
         print_int count;
         print_newline ();
         if is_rectangle_valid matrix a b then
           (max max_area (area a b), count + 1)
         else (max_area, count + 1))
       (0, 0)

let _ = print_int (fst part_2)

(* let to_01 matrix = *)
(*   Array.map (fun row -> Array.map (fun c -> if c then "#" else ".") row) matrix *)
(**)
(* let _ = print_maze2 matrix *)
(* let m = to_01 matrix *)
