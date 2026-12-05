(** Day 5: Rhythmic Factory

    Push buttons on a microwave

    - [A] appends to value
    - [*A] inplace mult
    - [/A] inplace int div
    - [A->B] Replace digit
    - [oct] Replaces number with octal digits
    - [bksp] Removes rightmost digit (or go to zero) *)

let append_button button n = (n * 10) + button
let mul_button button n = n * button
let div_button button n = n / button

let repl_button a b n =
  n |> Int.to_string |> String.replace_all ~sub:a ~by:b |> int_of_string

let bksp_button n = n / 10
let oct_button n = n |> Printf.sprintf "%o" |> int_of_string

(** Hand-compile input into functions *)
let buttons =
  [
    mul_button 5;
    mul_button 6;
    append_button 1;
    oct_button;
    repl_button "0" "8";
    bksp_button;
    append_button 7;
    div_button 3;
    repl_button "1" "9";
  ]

let apply_buttons n buttons =
  buttons
  |> List.filter_map (fun b ->
      let result = b n in
      if result < 10000 then Some result else None)

let part1 buttons =
  let round1 = apply_buttons 0 buttons in
  let round2 =
    round1 |> List.map (fun v -> apply_buttons v buttons) |> List.flatten
  in
  let round3 =
    round2 |> List.map (fun v -> apply_buttons v buttons) |> List.flatten
  in
  round3 |> List.sort_uniq compare |> List.fold_left ( + ) 0

module IntSet = Set.Make (Int)

let print_set s =
  let string =
    "{"
    ^ String.concat ", " (s |> IntSet.elements |> List.map string_of_int)
    ^ "}"
  in
  print_endline string

(** Try all buttons on all known values and loop until we don't find any new
    values to try *)
let part2 buttons =
  let rec loop vals seen =
    let next_generation =
      vals |> IntSet.elements
      |> List.map (fun v -> apply_buttons v buttons)
      |> List.flatten
    in
    let unseen = IntSet.diff (next_generation |> IntSet.of_list) seen in
    if IntSet.cardinal unseen = 0 then
      seen |> IntSet.elements |> List.fold_left ( + ) 0
    else loop unseen (IntSet.union seen unseen)
  in
  loop (IntSet.empty |> IntSet.add 0) IntSet.empty

let main () =
  Printf.printf "Day 5\n=====\nPart 1: %d\nPart 2: %d\n" (part1 buttons)
    (part2 buttons)
