(* Advent of Code Day 3 - Problem 1 *)
(* Theme: Advent of Recursion *)

(* Sign detection using compare (bit-level recursion),
other alternatives not feasible in reasonable runtime *)
let sign_of n = compare n 0
let less_than a b = sign_of (b - a) = 1
let greater_than a b = less_than b a
let greater_than_or_equal a b = greater_than a b || a = b

let integer_multiply a b =
  let rec loop curr_a curr_b acc =
    if curr_b = 0 then acc
    else
      let new_acc = if curr_b land 1 = 1 then acc + curr_a else acc in
      loop (curr_a lsl 1) (curr_b lsr 1) new_acc
  in
  loop a b 0

let string_length s =
  let rec loop i =
    try
      let _ = s.[i] in
      loop (i + 1)
    with Invalid_argument _ -> i
  in
  loop 0

let char_code c =
  let rec loop code =
    if Char.chr code = c then code
    else loop (code + 1)
  in
  loop 0

let char_to_digit c =
  let zero_code = char_code '0' in
  let c_code = char_code c in
  c_code - zero_code

let rec list_rev lst acc =
  match lst with
  | [] -> acc
  | h :: t -> list_rev t (h :: acc)

let find_max_with_index s start end_idx =
  let rec loop i max_digit max_idx =
    if greater_than_or_equal i end_idx then (max_digit, max_idx)
    else
      let d = char_to_digit s.[i] in
      if greater_than d max_digit then loop (i + 1) d i
      else loop (i + 1) max_digit max_idx
  in
  loop start (-1) (-1)

let find_max_in_range s start end_idx =
  let rec loop i max_digit =
    if greater_than_or_equal i end_idx then max_digit
    else
      let d = char_to_digit s.[i] in
      let new_max = if greater_than d max_digit then d else max_digit in
      loop (i + 1) new_max
  in
  loop start (-1)

let process_line s =
  let n = string_length s in
  if less_than n 2 then 0
  else
    let (first_digit, first_idx) = find_max_with_index s 0 (n - 1) in
    let second_digit = find_max_in_range s (first_idx + 1) n in
    integer_multiply first_digit 10 + second_digit

let read_lines filename =
  let ic = open_in filename in
  let rec read_all acc =
    try
      let line = input_line ic in
      read_all (line :: acc)
    with End_of_file ->
      close_in ic;
      list_rev acc []
  in
  read_all []

let rec joltage_sum lines acc =
  match lines with
  | [] -> acc
  | line :: rest -> joltage_sum rest (acc + process_line line)

let () =
  let start_time = Sys.time () in
  let lines = read_lines "input.txt" in
  let total_joltage = joltage_sum lines 0 in
  let end_time = Sys.time () in
  Printf.printf "Joltage Sum: %d\n" total_joltage;
  Printf.printf "Time: %.4fs\n" (end_time -. start_time)
