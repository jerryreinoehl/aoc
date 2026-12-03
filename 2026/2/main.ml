let read_string filename =
  In_channel.with_open_text filename In_channel.input_all

let waypoint_to_int = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> assert false

let waypoint_count = 6

let (mod) x y =
  let res = x mod y in
  if res < 0 then
    res + y
  else
    x

let distance waypoints =
  let prev = ref 0 in
  String.fold_left (fun acc c ->
    let waypoint_val = waypoint_to_int c in
    let dist = waypoint_val - !prev in
    prev := waypoint_val;
    if dist < 1 then
      acc + dist + waypoint_count
    else
      acc + dist
  ) 0 waypoints

let add_one tbl k =
  match Hashtbl.find_opt tbl k with
  | Some v -> Hashtbl.replace tbl k (v + 1)
  | None -> Hashtbl.add tbl k 1

let print_hashtbl tbl =
  Hashtbl.iter (fun k v -> Printf.printf "%c -> %d\n" k v) tbl

let count waypoints =
  let tbl = Hashtbl.create 256 in
  String.iter (fun c -> add_one tbl c) waypoints;
  tbl

let hashtbl_to_list tbl =
  Hashtbl.fold (fun k v l -> (k, v) :: l) tbl []

let list_sort_normalized waypoint_start l =
  let start_val = waypoint_to_int waypoint_start in
  let normalize waypoint = ((waypoint_to_int waypoint) - start_val - 1) mod waypoint_count in
  List.sort (fun (k, _) (k', _) -> Int.compare (normalize k') (normalize k)) l

let print_list l =
  List.iter (fun (k, v) -> Printf.printf "%c -> %d\n" k v) l

let () =
  let waypoints = String.trim (read_string "input") in

  (* Part 1 *)
  let dist = distance waypoints in
  Printf.printf "%d\n" dist;

  (* Part 2 *)
  let start = waypoints.[0] in
  let counts = count waypoints in
  let list = hashtbl_to_list counts in
  let sorted = list_sort_normalized 'r' list in
  let s = ref "" in
  List.iter (fun (k, v) ->
    for i = 0 to v - 1 do
      s := !s ^ String.make 1 k
    done
  ) sorted;
  Printf.printf "%s\n" !s;
  Printf.printf "%d\n" (distance !s);
