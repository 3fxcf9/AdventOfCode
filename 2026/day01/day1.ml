let rec insert assoc item =
  match assoc with
  | [] -> [ (item, 1) ]
  | (i, c) :: rest when i = item -> (i, c + 1) :: rest
  | first :: rest -> first :: insert rest item

let sorted =
  In_channel.with_open_bin "input" In_channel.input_lines
  |> List.map int_of_string |> List.fold_left insert []
  |> List.sort (fun (_, a) (_, b) -> compare a b)
  |> List.map fst
;;

sorted |> List.rev |> List.filteri (fun i _ -> i < 3) |> List.fold_left ( * ) 1 |> Printf.printf "Part 1: %d\n" ;;
sorted |> List.filteri (fun i _ -> i < 3) |> List.fold_left ( * ) 1 |> Printf.printf "Part 2: %d\n"
