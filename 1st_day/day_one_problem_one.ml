(* Advent of Code Day 1 - Problem 1 *)
(* Theme: Advent of Recursion *)

let rec find_sign n pos neg =
  if n = 0 then 0
  else if n = pos then 1
  else if n = neg then -1
  else find_sign n (pos + 1) (neg - 1)

let sign_of n = find_sign n 1 (-1)
let less_than a b = sign_of (b - a) = 1
let absolute_value n = if sign_of n = -1 then -n else n

let rec modulo a b =
  if b = 0 then failwith "modulo by zero"
  else
    let abs_b = absolute_value b in
    if less_than a 0 then
      if less_than (-a) abs_b then a
      else modulo (a + abs_b) b
    else if less_than a abs_b then a
    else modulo (a - abs_b) b

let read_lines filename =
  let ic = open_in filename in
  let rec read_all acc =
    try
      let line = input_line ic in
      read_all (line :: acc)
    with End_of_file ->
      close_in ic;
      List.rev acc
  in
  read_all []

let parse_instruction s =
  let direction = s.[0] in
  let distance = int_of_string (String.sub s 1 (String.length s - 1)) in
  (direction, distance)

let password_instructions instrs =
  let rec loop remaining sum count =
    match remaining with
    | [] -> count
    | (dir, dist) :: rest ->
        let new_sum = match dir with
          | 'L' -> sum - dist
          | 'R' -> sum + dist
          | _ -> sum
        in
        let landed = if modulo new_sum 100 = 0 then 1 else 0 in
        loop rest new_sum (count + landed)
  in
  loop instrs 50 0

let () =
  let start_time = Sys.time () in
  let lines = read_lines "input.txt" in
  let instructions = List.map parse_instruction lines in
  let password = password_instructions instructions in
  let end_time = Sys.time () in
  Printf.printf "Password: %d\n" password;
  Printf.printf "Time: %.4fs\n" (end_time -. start_time)
