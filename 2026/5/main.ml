module Fancy_microwave = struct
  type button =
    | Number of int
    | Multiply of int
    | Divide of int
    | Replace of (int * int)
    | Octal
    | Backspace
    | None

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
      | ' ' -> loop (i + 1) tokens last_num Divide
      | '-' ->
          if starts_with str "->" i then loop (i + 2) tokens last_num (Replace last_num)
          else assert false
      | _ ->
          if starts_with str "bksp" i then loop (i + 4) (tokens @ [Backspace]) last_num Ignore
          else if starts_with str "oct" i then loop (i + 3) (tokens @ [Octal]) last_num Ignore
          else assert false
    in
    loop 0 [] ' ' Number
end

let () =
  Printf.printf "%s\n" "Hello"
