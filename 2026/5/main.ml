module Fancy_microwave = struct
  type button =
    | Number of int
    | Multiply of int
    | Divide of int
    | Replace of (int * int)
    | Octal
    | Backspace

  let button_to_string = function
    | Number x -> "Number " ^ Int.to_string x
    | Multiply x -> "Multiply " ^ Int.to_string x
    | Divide x -> "Divide " ^ Int.to_string x
    | Replace (x, y) -> "Replace " ^ Int.to_string x ^ " " ^ Int.to_string y
    | Octal -> "Octal"
    | Backspace -> "Backspace"

  let int_of_char char = String.of_char char |> int_of_string
  let number_of_char char = Number (int_of_char char)
  let multiply_of_char char = Multiply (int_of_char char)
  let divide_of_char char = Divide (int_of_char char)
  let replace_of_chars char1 char2 = Replace (int_of_char char1, int_of_char char2)

  let starts_with str prefix start =
    let str_len = String.length str in
    let prefix_len = String.length prefix in
    let rec check i j =
      if j = prefix_len then true
      else if i + j = str_len then false
      else if str.[i + j] = prefix.[j] then check i (j + 1)
      else false
    in
    check start 0

  type op = Number | Multiply | Divide | Replace of char | Ignore

  let tokenize str =
    let str_len = String.length str in
    let rec loop i tokens last_num last_op =
      if i >= str_len then tokens else
      match str.[i] with
      | '[' -> loop (i + 1) tokens last_num Number
      | ']' -> (
          match last_op with
          | Number -> loop (i + 1) (tokens @ [number_of_char last_num]) last_num last_op
          | Multiply -> loop (i + 1) (tokens @ [multiply_of_char last_num]) last_num last_op
          | Divide -> loop (i + 1) (tokens @ [divide_of_char last_num]) last_num last_op
          | Replace x -> loop (i + 1) (tokens @ [replace_of_chars x last_num]) last_num last_op
          | Ignore -> loop (i + 1) tokens last_num last_op
        )
      | '0'..'9' as c -> loop (i + 1) tokens c last_op
      | '*' -> loop (i + 1) tokens last_num Multiply
      | '/' -> loop (i + 1) tokens last_num Divide
      | ' ' -> loop (i + 1) tokens last_num last_op
      | '-' ->
          if starts_with str "->" i then loop (i + 2) tokens last_num (Replace last_num)
          else assert false
      | _ ->
          if starts_with str "bksp" i then loop (i + 4) (tokens @ [Backspace]) last_num Ignore
          else if starts_with str "oct" i then loop (i + 3) (tokens @ [Octal]) last_num Ignore
          else assert false
    in
    loop 0 [] ' ' Number

  let replace_digit num x y =
    String.replace_all ~sub:(Int.to_string x) ~by:(Int.to_string y) (Int.to_string num)
    |> int_of_string

  let to_octal num = Printf.sprintf "%o" num |> int_of_string

  let parse_tokens ?(init=0) tokens =
    let rec loop (tokens : button list) state prev_state =
      (* Fancy microwave can only display four digits :( *)
      if state > 9999 then loop tokens prev_state prev_state else
      match tokens with
      | [] -> state
      | Number x :: tl -> loop tl (state * 10 + x) state
      | Multiply x :: tl -> loop tl (state * x) state
      | Divide x :: tl -> loop tl (state / x) state
      | Replace (x, y) :: tl -> loop tl (replace_digit state x y) state
      | Octal :: tl -> loop tl (to_octal state) state
      | Backspace :: tl -> loop tl (state / 10) state
    in
    loop tokens init 0

  let parse str = parse_tokens (tokenize str)

  let sum_of_unique ?(max_depth=0) tokens =
    let cache : (int * button, int) Hashtbl.t = Hashtbl.create 4096 in
    let seen_values : (int, bool) Hashtbl.t = Hashtbl.create 4096 in
    let sum = ref 0 in
    let rec loop queue =
      match Queue.take_opt queue with
      | None -> ()
      | Some (init, token, depth) -> (
        if max_depth > 0 && depth >= max_depth then loop queue else
        match Hashtbl.find_opt cache (init, token) with
        | Some value -> loop queue
        | None -> (
          let value = parse_tokens ~init:init [token] in
          Hashtbl.add cache (init, token) value;
          let () = match Hashtbl.find_opt seen_values value with
          | Some seen -> ()
          | None -> (
            Hashtbl.add seen_values value true;
            sum := !sum + value;
          ) in
          tokens |> List.iter (fun t -> Queue.push (value, t, depth + 1) queue);
          loop queue;
        );
      )
    in
    let queue = Queue.create () in
    tokens |> List.iter (fun t -> Queue.push (0, t, 0) queue);
    loop queue;
    !sum
end

let read_string filename =
  In_channel.with_open_text filename In_channel.input_all

let () =
  let input = read_string "input" |> String.trim in
  let buttons = Fancy_microwave.tokenize input in

  Fancy_microwave.sum_of_unique ~max_depth:3 buttons
  |> Printf.printf "%d\n";

  Fancy_microwave.sum_of_unique buttons
  |> Printf.printf "%d\n";
