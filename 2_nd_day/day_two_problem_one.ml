(* Advent of Code Day 2 - Problem 1 *)
(* Theme: Advent of Recursion *)

(* Sign detection using compare (bit-level recursive at CPU),
other alternatives not feasible in reasonable runtime *)
let sign_of n = compare n 0
let less_than a b = sign_of (b - a) = 1
let greater_than a b = less_than b a
let less_than_or_equal a b = less_than a b || a = b
let greater_than_or_equal a b = greater_than a b || a = b
let absolute_value n = if sign_of n = -1 then 0 - n else n
let min_of a b = if less_than a b then a else b
let max_of a b = if greater_than a b then a else b

let power_of_10 n =
  let rec loop exp acc =
    if exp = 0 then acc
    else loop (exp - 1) (acc + acc + acc + acc + acc + acc + acc + acc + acc + acc)
  in
  loop n 1

let count_digits n =
  let rec loop d threshold =
    if less_than n threshold then d
    else loop (d + 1) (threshold + threshold + threshold + threshold + threshold + threshold + threshold + threshold + threshold + threshold)
  in
  if n = 0 then 1
  else loop 1 10

(* Recursive multiplication using Russian peasant method - O(log n) instead of O(n) *)
let integer_multiply a b =
  let a_neg = less_than a 0 in
  let b_neg = less_than b 0 in
  let abs_a = absolute_value a in
  let abs_b = absolute_value b in
  let rec loop curr_a curr_b acc =
    if curr_b = 0 then acc
    else
      let new_acc = if curr_b land 1 = 1 then acc + curr_a else acc in
      loop (curr_a lsl 1) (curr_b lsr 1) new_acc
  in
  let result = loop abs_a abs_b 0 in
  if a_neg = b_neg then result else (0 - result)

(* Recursive integer division using subtraction with doubling - O(log n) instead of O(n) *)
let integer_division a b =
  if b = 0 then failwith "division by zero"
  else if a = 0 then 0
  else
    let abs_a = absolute_value a in
    let abs_b = absolute_value b in
    let a_neg = less_than a 0 in
    let b_neg = less_than b 0 in
    let rec find_shift dividend divisor shift =
      let doubled = divisor lsl 1 in
      if greater_than doubled dividend || less_than doubled 0 then shift
      else find_shift dividend doubled (shift + 1)
    in
    let rec divide dividend quotient =
      if less_than dividend abs_b then quotient
      else
        let shift = find_shift dividend abs_b 0 in
        let subtractor = abs_b lsl shift in
        divide (dividend - subtractor) (quotient + (1 lsl shift))
    in
    let quot = divide abs_a 0 in
    if a_neg = b_neg then quot else (0 - quot)

let modulo a b =
  if b = 0 then failwith "modulo by zero"
  else
    let quot = integer_division a b in
    a - integer_multiply quot b

(* Generate double number *)
let make_double base =
  let k = count_digits base in
  let p = power_of_10 k in
  integer_multiply base p + base

let min_k_digit_number k = if k = 1 then 1 else power_of_10 (k - 1)
let max_k_digit_number k = power_of_10 k - 1

let count_doubles_with_k k lo hi =
  let min_base = min_k_digit_number k in
  let max_base = max_k_digit_number k in
  let p = power_of_10 k in
  let rec loop base count sum =
    if greater_than base max_base then (count, sum)
    else
      let double_num = integer_multiply base p + base in
      if greater_than double_num hi then (count, sum)
      else if less_than double_num lo then
        loop (base + 1) count sum
      else
        loop (base + 1) (count + 1) (sum + double_num)
  in
  loop min_base 0 0

let count_doubles lo hi =
  let max_digits = count_digits hi in
  let max_k = integer_division (max_digits + 1) 2 in
  let rec loop k total_count total_sum =
    if greater_than k max_k then (total_count, total_sum)
    else
      let (c, s) = count_doubles_with_k k lo hi in
      loop (k + 1) (total_count + c) (total_sum + s)
  in
  loop 1 0 0

let read_line filename =
  let ic = open_in filename in
  let line = input_line ic in
  close_in ic;
  line

let split_on_char c s =
  let len = String.length s in
  let rec find_next i =
    if greater_than_or_equal i len then len
    else if s.[i] = c then i
    else find_next (i + 1)
  in
  let rec split start acc =
    if greater_than_or_equal start len then List.rev acc
    else
      let next = find_next start in
      let part = String.sub s start (next - start) in
      if less_than next len then split (next + 1) (part :: acc)
      else List.rev (part :: acc)
  in
  split 0 []

let parse_tuple s =
  match split_on_char '-' s with
  | [left; right] -> (int_of_string (String.trim left), int_of_string (String.trim right))
  | _ -> failwith "Invalid tuple"

let parse_tuples line =
  let rec map_parse lst acc =
    match lst with
    | [] -> List.rev acc
    | h :: t -> map_parse t (parse_tuple h :: acc)
  in
  map_parse (split_on_char ',' line) []

let rec aggregate tuples total_count total_sum =
  match tuples with
  | [] -> (total_count, total_sum)
  | (lo, hi) :: rest ->
      let (c, s) = count_doubles lo hi in
      aggregate rest (total_count + c) (total_sum + s)

let () =
  let t0 = Sys.time () in
  let line = read_line "input.txt" in
  let tuples = parse_tuples line in
  let (count, sum) = aggregate tuples 0 0 in
  Printf.printf "Total double numbers: %d\n" count;
  Printf.printf "Sum of double numbers: %d\n" sum;
  Printf.printf "Time: %.3fs\n" (Sys.time () -. t0)
