module Barcode = struct
  let prefix pre sub =
    let sub_len = String.length sub in
    let b = Bytes.of_string pre in
    let rec check i =
      if i = sub_len then true
      else if pre.[i] = sub.[i] || sub.[i] = '?' then
        check (i + 1)
      else if pre.[i] = '?' then (
        Bytes.set b i sub.[i];
        check (i + 1)
      ) else
        false
    in
    if check 0 then Some (Bytes.to_string b) else None

  let smallest_prefix str =
    let str_len = String.length str in
    let pre = ref (String.take_first 1 str) in
    let rec check start len =
      if start > str_len then ()
      else match prefix !pre (String.sub str start (Int.min len (str_len - start))) with
      | Some p -> pre := p; check (start + len) len
      | None -> pre := (String.take_first (len + 1) str); check 0 (len + 1)
    in
    check 0 1;
    !pre
end

let read_lines filename =
  In_channel.with_open_text filename In_channel.input_lines

let () =
  let lines = read_lines "input" in

  (* Part 1 *)
  lines
  |> List.map Barcode.smallest_prefix
  |> List.fold_left (fun acc s -> acc + String.length s) 0
  |> Printf.printf "%d\n";

  (* Part 2 *)
  lines
  |> List.fold_left (fun acc s -> acc ^ s) ""
  |> Barcode.smallest_prefix
  |> String.length
  |> Printf.printf "%d\n";
