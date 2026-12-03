module Char_counter : sig
  type t
  val create : ?size:int -> unit -> t
  val insert : t -> char -> unit
  val of_string : string -> t
  val print : t -> unit
end = struct
  type t = (char, int) Hashtbl.t
  let create ?(size=256) () = Hashtbl.create size

  let insert counter k =
    match Hashtbl.find_opt counter k with
    | Some v -> Hashtbl.replace counter k @@ v + 1
    | None -> Hashtbl.add counter k 1

  let of_string s =
    let counter = create ~size:256 () in
    String.iter (insert counter) s;
    counter

  let print counter =
    Hashtbl.iter (Printf.printf "%c -> %d\n") counter
end
