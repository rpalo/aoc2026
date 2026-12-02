(** Day 2: Fulminating Farmland

    Help a robot travel to waypoints named for colors r o y g b v. *)

(** Generate an infinite cycle of these letters to seek through *)
let letters () = String.to_seq "oygbvr" |> Seq.cycle

(** Returns (number of steps, new cycle state) after stepping to the next
    'target' *)
let step queue target =
  let rec loop queue target count =
    match queue () with
    | Seq.Nil -> failwith "Never"
    | Seq.Cons (value, new_queue) when value = target -> (count + 1, new_queue)
    | Seq.Cons (_, new_queue) -> loop new_queue target (count + 1)
  in
  match target with
  | 'r' | 'o' | 'y' | 'g' | 'b' | 'v' -> loop queue target 0
  | c -> failwith "Invalid arg"

(** Returns the total number of steps it takes to move from next color to next
    color following the characters in `s` *)
let step_string s =
  let total_steps, _ =
    String.fold_left
      (fun acc c ->
        let steps, queue = acc in
        let new_steps, new_queue = step queue c in
        (* Printf.printf "char %c, acc: %d, new: %d\n" c steps new_steps; *)
        (steps + new_steps, new_queue))
      (0, letters ())
      s
  in
  total_steps

(** Count how many at the beginning of `chars` aren't in `s` *)
let count_missing_at_front s chars =
  let rec loop s chars acc =
    match chars with
    | [] -> 0
    | c :: rest when not (String.contains s c) -> loop s rest (acc + 1)
    | _ :: rest -> acc
  in
  loop s chars 0

(** Calculate how far you could go if you always chose the next remaining
    instruction that moved you the furthest.

    Abuses some math that you multiply by 6 no matter what character you're
    stepping to if doing a full loop plus some hacks to deal with stepping "one
    short" to go to the next available character option, which will be 5 (the
    max) - however many at the tail of rvbgyo aren't present at all. *)
let max_steps s =
  let count = String.length s in
  (count * 6) - 5 + count_missing_at_front s [ 'o'; 'y'; 'g'; 'b'; 'v'; 'r' ]

let main () =
  let text =
    In_channel.with_open_text "../data/day2.txt" In_channel.input_all
    |> String.trim
  in
  Printf.printf "Day 2:\n=====\nPart 1: %d\nPart 2: %d\n" (step_string text)
    (max_steps text)

let () =
  assert (step_string "roygbv" = 11);
  assert (step_string "vbgyor" = 30);
  assert (step_string "vvvvvv" = 35);
  assert (max_steps "vrvbvg" = 33);
  assert (max_steps "groovyyoyo" = 55);
  assert (max_steps "roygbvroygbvroygbv" = 103)
