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

let () =
  let waypoints = String.trim (read_string "input") in
  let dist = distance waypoints in
  Printf.printf "%d\n" dist
