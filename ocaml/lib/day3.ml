(** Day 3: Foggy Forest

    Figure out which trees in a forest make squares *)

module Point = struct
  type t = int * int

  let compare (x1, y1) (x2, y2) =
    match Int.compare y1 y2 with 0 -> Int.compare x1 x2 | i -> i
end

module PointSet = Set.Make (Point)

(** Parse a char grid into a set of X, Y points that are trees *)
let parse_grid text =
  text |> String.split_on_char '\n'
  |> List.mapi (fun y line ->
      line |> String.to_seqi
      |> Seq.filter_map (fun (x, c) -> if c == '#' then Some (x, y) else None)
      |> List.of_seq)
  |> List.flatten
  |> List.fold_left (fun acc (x, y) -> PointSet.add (x, y) acc) PointSet.empty

(** Count up the number of 4-point groups that make squares for a certain
    definition of square.

    @param pointset The set of points we're considering
    @param is_corner_for
      A function that declares whether p2 is a valid corner candidate for p1
    @param is_square
      A function that decides whether two points can make a square, given the
      other points available in the set
    @return The total number of valid squares *)
let count_squares pointset is_corner_for is_square =
  PointSet.fold
    (fun (x1, y1) acc ->
      let corners =
        PointSet.filter
          (fun (x2, y2) -> is_corner_for (x1, y1) (x2, y2))
          pointset
      in
      acc
      + PointSet.fold
          (fun (x2, y2) count ->
            if is_square (x1, y1) (x2, y2) pointset then count + 1 else count)
          corners 0)
    pointset 0

let is_right_corner (x1, y1) (x2, y2) = y1 == y2 && x2 > x1

let is_right_square (x1, y1) (x2, y2) pointset =
  let y2 = y1 + (x2 - x1) in
  PointSet.mem (x1, y2) pointset && PointSet.mem (x2, y2) pointset

let part1 pointset = count_squares pointset is_right_corner is_right_square
let is_tilted_corner (x1, y1) (x2, y2) = y2 >= y1 && x2 > x1

let is_tilted_square (x1, y1) (x2, y2) pointset =
  let x3 = x1 - (y2 - y1) in
  let y3 = y1 + (x2 - x1) in
  let x4 = x2 - (y2 - y1) in
  let y4 = y2 + (x2 - x1) in
  PointSet.mem (x3, y3) pointset && PointSet.mem (x4, y4) pointset

let part2 pointset = count_squares pointset is_tilted_corner is_tilted_square

let main () =
  let text =
    In_channel.with_open_text "../data/day3.txt" In_channel.input_all
  in
  let squares = parse_grid text in
  Printf.printf "Day 3\n=====\nPart 1: %d\nPart 2: %d\n" (part1 squares)
    (part2 squares)

let () =
  let grid = {|#.#.#
.....
#.#.#
.....
#.#.#|} in

  assert (part1 (parse_grid grid) = 5);

  let grid2 = {|#####
#####
#####
#####
#####|} in
  assert (part1 (parse_grid grid2) = 30);

  let grid3 = {|..#....
....#..
.#....#
...#...
#....#.
..#....
....#..|} in
  assert (part2 (parse_grid grid3) = 6);

  let grid4 = {|#######
#######
#######
#######
#######
#######
#######|} in
  assert (part2 (parse_grid grid4) = 196)
