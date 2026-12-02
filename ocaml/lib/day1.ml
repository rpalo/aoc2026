module IdCounter = Map.Make (String)

let count acc line =
  IdCounter.update (String.trim line)
    (function None -> Some 1 | Some count -> Some (count + 1))
    acc

let read_count filename =
  In_channel.with_open_text filename (fun ic ->
      In_channel.fold_lines count IdCounter.empty ic)

let most_common counter n =
  let sorted =
    IdCounter.bindings counter
    |> List.sort (fun (_k1, v1) (_k2, v2) -> compare v2 v1)
  in
  match n with Some n -> List.take n sorted | None -> sorted

let part1 counter =
  most_common counter (Some 3)
  |> List.fold_left (fun acc curr -> acc * (int_of_string @@ fst curr)) 1

let least_common counter n =
  let sorted =
    IdCounter.bindings counter
    |> List.sort (fun (_k1, v1) (_k2, v2) -> compare v1 v2)
  in
  match n with Some n -> List.take n sorted | None -> sorted

let part2 counter =
  least_common counter (Some 3)
  |> List.fold_left (fun acc curr -> acc * (int_of_string @@ fst curr)) 1

let print_counter c = IdCounter.iter (fun k v -> Format.printf "%S: %d\n" k v) c

let main () =
  let counter = read_count "../data/day1.txt" in
  Printf.printf "Day 1:\n=====\nPart 1: %d\nPart 2: %d\n" (part1 counter)
    (part2 counter)
