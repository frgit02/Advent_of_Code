(* Advent of Code Day 2 - Problem 2 *)
(* Theme: Advent of Recursion *)

(* Sign detection using compare (bit-level recursion),
other alternatives not feasible in reasonable runtime *)
let sign_of n = compare n 0
let less_than a b = sign_of (b - a) = 1
let greater_than a b = less_than b a
let less_than_or_equal a b = less_than a b || a = b
let greater_than_or_equal a b = greater_than a b || a = b
let absolute_value n = if sign_of n = -1 then 0 - n else n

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

let min_k_digit_number k = if k = 1 then 1 else power_of_10 (k - 1)
let max_k_digit_number k = power_of_10 k - 1

(* Generate repeated number *)
let make_repeated base r =
  let k = count_digits base in
  let p = power_of_10 k in
  let rec loop reps acc =
    if reps = 0 then acc
    else loop (reps - 1) (integer_multiply acc p + base)
  in
  loop r 0

let is_canonical base k =
  let rec check_divisor d =
    if greater_than d (integer_division k 2) then true
    else if modulo k d = 0 then
      let reps = integer_division k d in
      let repunit = integer_division (power_of_10 k - 1) (power_of_10 d - 1) in
      let small_base = integer_division base repunit in
      let candidate = make_repeated small_base reps in
      if candidate = base then false
      else check_divisor (d + 1)
    else check_divisor (d + 1)
  in
  check_divisor 1

let count_with_k_and_r k r lo hi =
  let min_base = min_k_digit_number k in
  let max_base = max_k_digit_number k in
  let rec loop base count sum =
    if greater_than base max_base then (count, sum)
    else
      let repeated_num = make_repeated base r in
      if greater_than repeated_num hi then (count, sum)
      else if less_than repeated_num lo then
        loop (base + 1) count sum
      else if is_canonical base k then
        loop (base + 1) (count + 1) (sum + repeated_num)
      else
        loop (base + 1) count sum
  in
  loop min_base 0 0

let count_repeated lo hi =
  let max_total_digits = count_digits hi in
  let rec loop_k k total_count total_sum =
    if greater_than k (integer_division max_total_digits 2) then (total_count, total_sum)
    else
      let rec loop_r r count sum =
        if greater_than (integer_multiply k r) max_total_digits then (count, sum)
        else
          let (c, s) = count_with_k_and_r k r lo hi in
          loop_r (r + 1) (count + c) (sum + s)
      in
      let (added_c, added_s) = loop_r 2 0 0 in
      loop_k (k + 1) (total_count + added_c) (total_sum + added_s)
  in
  loop_k 1 0 0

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
      let (c, s) = count_repeated lo hi in
      aggregate rest (total_count + c) (total_sum + s)

let () =
  let t0 = Sys.time () in
  let line = read_line "input.txt" in
  let tuples = parse_tuples line in
  let (count, sum) = aggregate tuples 0 0 in
  Printf.printf "Total repeated numbers: %d\n" count;
  Printf.printf "Sum of repeated numbers: %d\n" sum;
  Printf.printf "Time: %.3fs\n" (Sys.time () -. t0)
