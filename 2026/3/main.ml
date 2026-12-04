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
end
