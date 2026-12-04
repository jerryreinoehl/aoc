module Grid : sig
  type t
  type cell = Tree | Ground

  val cell_to_char : cell -> char
  val cell_of_char : char -> cell

  val create : int -> int -> t
  val rows : t -> int
  val cols : t -> int

  val set : t -> int -> int -> cell -> unit
  val get : t -> int -> int -> cell

  val print : t -> unit
  val of_string : string -> t

  val count_trees : t -> int
end = struct
  type t = bytes array
  type cell = Tree | Ground

  let cell_to_char = function Tree -> '#' | Ground -> '.'
  let cell_of_char = function '#' -> Tree | '.' -> Ground | _ -> assert false

  let create rows cols = Array.init rows @@ fun _ -> Bytes.init cols @@ fun _ -> cell_to_char Ground

  let rows t = Array.length t
  let cols t = Bytes.length t.(0)

  let set t row col cell = Bytes.set t.(row) col (cell_to_char cell)
  let get t row col = Bytes.get t.(row) col |> cell_of_char

  let print t =
    let print_row row =
      Bytes.iter (Printf.printf "%c") row;
      Printf.printf "\n";
    in
    Array.iter print_row t

  let of_string s =
    let lines = String.split_all ~sep:"\n" s
      |> List.map String.trim
      |> List.filter (Fun.negate String.is_empty)
    in
    let rows = List.length lines in
    let cols = String.length @@ List.hd lines in
    let grid = create rows cols in
    let i = ref 0 in
    lines |> List.iter (fun l ->
      grid.(!i) <- Bytes.of_string l;
      incr i;
    );
    grid

  let cell_tree_count t row col =
    let count = ref 0 in
    let span = Int.min row col in
    let mcol = cols t - 1 in
    for i = 1 to span do
      if (get t row col = Tree) then
        let max_rot = Int.min (mcol - col) (row - i) in
        for rot = 0 to max_rot do
          let is_tree = List.for_all (fun (r, c) -> get t r c = Tree) [
            (row - i), (col + rot);
            (row - rot), (col - i);
            (row - i - rot), (col - i + rot);
          ] in
          if is_tree then incr count
        done
    done;
    !count

  let count_trees t =
    let count = ref 0 in
    for row = 1 to rows t - 1 do
      for col = 1 to cols t - 1 do
        count := !count + cell_tree_count t row col
      done
    done;
    !count
end

let read_string filename =
  In_channel.with_open_text filename In_channel.input_all

let () =
  let g = Grid.of_string @@ read_string "input" in
  (*
  Grid.print g;
  Printf.printf "%d x %d\n" (Grid.rows g) (Grid.cols g);
  *)
  Printf.printf "%d\n" (Grid.count_trees g);;
