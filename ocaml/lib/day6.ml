(** Day 6: Obscured airfield

    Untangle and connect christmas lights together *)

(** Build the graph. From each corner, travel exactly 1 side-length away one
    side length is sqrt(nodes) Only one node will be that many nodes away from
    all four corners *)

module IntMap = Map.Make (Int)
module IntSet = Set.Make (Int)

let parse () =
  In_channel.with_open_text "../data/day6.txt" (fun ic ->
      In_channel.fold_lines
        (fun acc line ->
          match String.split_on_char '-' line with
          | a :: b :: _ ->
              let b_nodes =
                String.split_on_char ',' b |> List.map int_of_string
              in
              let a_node = int_of_string a in
              b_nodes
              |> List.fold_left
                   (fun acc b_node ->
                     acc
                     |> IntMap.add_to_list a_node b_node
                     |> IntMap.add_to_list b_node a_node)
                   acc
          | _ -> failwith "Bad line")
        IntMap.empty ic)

let find_corners (map : int list IntMap.t) : int list =
  IntMap.fold
    (fun key values acc -> if List.length values = 2 then key :: acc else acc)
    map []

let grid_size map = IntMap.cardinal map |> float_of_int |> sqrt |> int_of_float

let print_frontier f =
  Printf.printf "[%s]\n"
    (String.concat ", "
       (List.map (fun (id, dist) -> Printf.sprintf "(%d,%d)" id dist) f))

let nodes_n_away (map : int list IntMap.t) (distance : int) (start : int) :
    IntSet.t =
  let rec loop (frontier : (int * int) list) (seen : IntSet.t)
      (candidates : IntSet.t) : IntSet.t =
    let frontier =
      List.sort (fun (_, dist_a) (_, dist_b) -> compare dist_a dist_b) frontier
    in
    match frontier with
    | [] -> candidates
    | (candidate, candidate_distance) :: rest ->
        if candidate_distance = distance then
          loop rest seen (IntSet.add candidate candidates)
        else
          let neighbors =
            IntMap.find candidate map
            |> List.filter (fun v -> not (IntSet.mem v seen))
          in
          loop
            (List.map (fun n -> (n, candidate_distance + 1)) neighbors @ rest)
            (seen |> IntSet.add_seq (List.to_seq neighbors))
            candidates
  in
  loop [ (start, 0) ] IntSet.empty IntSet.empty

let set_to_string s =
  s |> IntSet.elements |> List.map string_of_int |> String.concat ", "

let part1 map =
  let size = grid_size map in
  let corners = find_corners map in
  match corners with
  | [] -> failwith "No corners found"
  | first :: rest -> (
      let first_candidates = nodes_n_away map (size - 1) first in
      List.fold_left
        (fun acc corner ->
          let candidates = nodes_n_away map (size - 1) corner in
          IntSet.inter candidates acc)
        first_candidates rest
      |> IntSet.elements
      |> function
      | [ center ] -> center
      | [] -> failwith "No matching center found"
      | items -> failwith (items |> List.map string_of_int |> String.concat ", ")
      )

let distance map a b =
  let rec loop frontier seen =
    let frontier =
      List.sort (fun (_, dist_a) (_, dist_b) -> compare dist_a dist_b) frontier
    in
    match frontier with
    | [] -> failwith "no more frontier"
    | (current, distance) :: rest ->
        if current = b then distance
        else
          let neighbors =
            IntMap.find current map
            |> List.filter (fun v -> not (IntSet.mem v seen))
          in
          loop
            (List.map (fun n -> (n, distance + 1)) neighbors @ rest)
            (seen |> IntSet.add_seq (List.to_seq neighbors))
  in
  loop [ (a, 0) ] IntSet.empty

let main () =
  let graph = parse () in
  Printf.printf "Distance to 1: %d\nDistance to 2: %d\nDistance to 3: %d\n"
    (distance graph 1 2026) (distance graph 2 2026) (distance graph 3 2026);
  Printf.printf "Day 6\n=====\nPart 1: %d\nPart 2: TODO\n" (part1 graph)
