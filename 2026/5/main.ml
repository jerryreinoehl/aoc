module Fancy_microwave = struct
  type button =
    | Number of int
    | Multiply of int
    | Divide of int
    | Replace of (int * int)
    | Octal
    | Backspace

  type token =
    | Start
    | End
    | Number of char
    | Multiply
    | Divide
    | Replace
    | Backspace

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

  let tokenize str =
    let str_len = String.length str in
    let rec loop i tokens =
      if i >= str_len then tokens else
      match str.[i] with
      | '[' -> loop (i + 1) (tokens @ [Start])
      | ']' -> loop (i + 1) (tokens @ [End])
      | '0'..'9' as c -> loop (i + 1) (tokens @ [Number c])
      | '*' -> loop (i + 1) (tokens @ [Multiply])
      | '/' -> loop (i + 1) (tokens @ [Divide])
      | ' ' -> loop (i + 1) tokens
      | '-' ->
          if starts_with str "->" i then loop (i + 2) (tokens @ [Replace])
          else assert false
      | _ ->
          if starts_with str "bksp" i then loop (i + 4) (tokens @ [Backspace])
          else assert false
    in
    loop 0 []
end

let () =
  Printf.printf "%s\n" "Hello"
