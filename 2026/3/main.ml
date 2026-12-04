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
      i := !i + 1;
    );
    grid
end

let read_string filename =
  In_channel.with_open_text filename In_channel.input_all

let () =
  let g = Grid.of_string @@ read_string "testinput" in
  Grid.print g;
  Printf.printf "%d x %d\n" (Grid.rows g) (Grid.cols g)
