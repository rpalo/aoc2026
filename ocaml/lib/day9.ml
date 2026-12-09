open Grid

let ( .%[;..] ) = Grid.( .%[;..] )

let decide_cell (g : char Grid.t) (r : int) (c : int) : char option =
  if
    String.contains "#LJ-" g.%[r - 1; c] && String.contains "|J7#" g.%[r; c - 1]
  then Some 'F'
  else if
    String.contains "#LJ-" g.%[r - 1; c] && String.contains "|FL#" g.%[r; c + 1]
  then Some '7'
  else if
    String.contains "#-7F" g.%[r + 1; c] && String.contains "#|7J" g.%[r; c - 1]
  then Some 'L'
  else if
    String.contains "#-7F" g.%[r + 1; c] && String.contains "#|FL" g.%[r; c + 1]
  then Some 'J'
  else if
    String.contains "F-L" g.%[r; c - 1] && String.contains "J-7" g.%[r; c + 1]
  then Some '-'
  else if
    String.contains "#-LJ" g.%[r - 1; c] && String.contains "#-7F" g.%[r + 1; c]
  then Some '-'
  else if
    String.contains "#|7J" g.%[r; c - 1] && String.contains "#|FL" g.%[r; c + 1]
  then Some '|'
  else if
    String.contains "F|7" g.%[r - 1; c] && String.contains "JL|" g.%[r + 1; c]
  then Some '|'
  else if
    String.contains "FL-" g.%[r; c - 1] && String.contains "|7F" g.%[r - 1; c]
  then Some 'J'
  else if
    String.contains "F|7" g.%[r - 1; c] && String.contains "-J7" g.%[r; c + 1]
  then Some 'L'
  else if
    String.contains "JL|" g.%[r + 1; c] && String.contains "-LF" g.%[r; c - 1]
  then Some '7'
  else if
    String.contains "JL|" g.%[r + 1; c] && String.contains "-7J" g.%[r; c + 1]
  then Some 'F'
  else None

let deduce_cells (g : char Grid.t) : char Grid.t =
  g
  |> Grid.mapi (fun cell r c ->
      if cell = '.' then
        let translated = decide_cell g r c |> Option.value ~default:cell in
        translated
      else cell)

let deduce_as_much_as_possible (g : char Grid.t) =
  let rec loop g =
    let next_gen = deduce_cells g in
    if next_gen = g then next_gen else loop next_gen
  in
  loop g

let score_grid g =
  g
  |> Grid.foldi
       (fun total cell r c ->
         let base =
           match cell with
           | '|' -> 2
           | '-' -> 3
           | 'F' -> 5
           | '7' -> 7
           | 'L' -> 11
           | 'J' -> 13
           | _ -> 0
         in
         total + (base * (r + (1000 * (c - 1)))))
       0

let grid_to_string (g : char Grid.t) =
  g.data
  |> Array.map (fun row -> String.init (Array.length row) (Array.get row))
  |> Array.to_list |> String.concat "\n"

let part1 g =
  let finished = g |> deduce_as_much_as_possible in
  print_endline (grid_to_string finished);
  finished |> score_grid

let main () =
  let text =
    In_channel.with_open_text "../data/day9.txt" In_channel.input_all
  in
  let grid = Grid.of_string text |> Grid.pad_with '#' in
  Printf.printf "Day 9\n=====\nPart 1: %d\nPart 2: TODO\n" (part1 grid)

let () =
  let grid =
    {|..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........|}
  in

  let parsed = Grid.of_string grid |> Grid.pad_with '#' in
  let finished = deduce_as_much_as_possible parsed in
  print_endline (grid_to_string finished);
  Printf.printf "%d\n" (score_grid finished)
