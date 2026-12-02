let read_file filename =
  In_channel.with_open_text filename In_channel.input_lines

let tbl = Hashtbl.create 256

let add_id tbl id =
  match Hashtbl.find_opt tbl id with
  | Some id' -> Hashtbl.replace tbl id (id' + 1)
  | None -> Hashtbl.add tbl id 1

let count ids =
  List.iter (fun id -> add_id tbl id) ids

let () =
  let ids = read_file "input" in
  count ids;

  (* Part 1 *)
  let prod =
    Hashtbl.fold (fun k v l -> (k, v) :: l) tbl []
    |> List.sort (fun (_, v) (_, v') -> Int.compare v' v)
    |> List.take 3
    |> List.fold_left (fun acc (id, _) -> acc * int_of_string id) 1
  in
  Printf.printf "%d\n" prod;

  (* Part 2 *)
  let prod =
    Hashtbl.fold (fun k v l -> (k, v) :: l) tbl []
    |> List.sort (fun (_, v) (_, v') -> Int.compare v v')
    |> List.take 3
    |> List.fold_left (fun acc (id, _) -> acc * int_of_string id) 1
  in
  Printf.printf "%d\n" prod;
