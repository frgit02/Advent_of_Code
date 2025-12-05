(* Advent of Code Day 1 - Problem 2 *)
(* Theme: Advent of Recursion *)

let rec find_sign n pos neg =
  if n = 0 then 0
  else if n = pos then 1
  else if n = neg then -1
  else find_sign n (pos + 1) (neg - 1)

let sign_of n = find_sign n 1 (-1)
let less_than a b = sign_of (b - a) = 1
let greater_than a b = less_than b a
let less_than_or_equal a b = less_than a b || a = b
let greater_than_or_equal a b = greater_than a b || a = b
let absolute_value n = if sign_of n = -1 then -n else n

let integer_division a b =
  if b = 0 then failwith "division by zero"
  else if a = 0 then 0
  else
    let abs_a = absolute_value a in
    let abs_b = absolute_value b in
    let a_neg = less_than a 0 in
    let b_neg = less_than b 0 in
    let rec loop rem q =
      if less_than rem abs_b then q
      else loop (rem - abs_b) (q + 1)
    in
    let quot = loop abs_a 0 in
    if a_neg = b_neg then quot else -quot

let rec modulo a b =
  if b = 0 then failwith "modulo by zero"
  else
    let abs_b = absolute_value b in
    if less_than a 0 then
      if less_than (-a) abs_b then a
      else modulo (a + abs_b) b
    else if less_than a abs_b then a
    else modulo (a - abs_b) b

let integer_multiplication a b =
  let a_neg = less_than a 0 in
  let b_neg = less_than b 0 in
  let abs_a = absolute_value a in
  let abs_b = absolute_value b in
  let rec loop acc count =
    if count = 0 then acc
    else loop (acc + abs_a) (count - 1)
  in
  let res = loop 0 abs_b in
  if a_neg = b_neg then res else -res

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

let count_hundreds_between a b =
  let lo, hi = if less_than a b then (a, b) else (b, a) in
  let first_mult = integer_multiplication ((integer_division lo 100) + 1) 100 in
  let first_mult =
    if less_than lo 0 && modulo lo 100 <> 0
    then integer_multiplication (integer_division lo 100) 100
    else first_mult in
  let first_mult = if less_than_or_equal first_mult lo then first_mult + 100 else first_mult in
  let last_mult = integer_multiplication (integer_division hi 100) 100 in
  let last_mult = if greater_than_or_equal last_mult hi then last_mult - 100 else last_mult in
  if less_than last_mult first_mult || greater_than first_mult last_mult then 0
  else (integer_division (last_mult - first_mult) 100) + 1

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
        let crossed = count_hundreds_between sum new_sum in
        loop rest new_sum (count + landed + crossed)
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
