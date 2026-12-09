module Grid = struct
  type 'a t = { rows : int; cols : int; data : 'a array array }

  let of_string s =
    let data =
      s |> String.split_on_char '\n'
      |> List.map (fun line -> String.to_seq line |> Array.of_seq)
      |> List.filter (fun row -> Array.length row > 0)
      |> Array.of_list
    in
    { rows = Array.length data; cols = Array.length (Array.get data 0); data }

  let ( .%[;..] ) g indices =
    match indices with
    | [| r; c |] ->
        (* Printf.printf "%d %d\n" r c; *)
        if r >= Array.length g.data then invalid_arg "row too beeg";
        if r < 0 then invalid_arg "row too smol";
        if c >= Array.length g.data.(r) then invalid_arg "col too beeg";
        if c < 0 then invalid_arg "col too smol";
        g.data.(r).(c)
    | _ -> invalid_arg "Expected array of 2 indices"

  let neighbors g indices =
    let r, c =
      match indices with
      | [| r; c |] -> g.data.(r).(c)
      | _ -> invalid_arg "Expected array of 2 indices"
    in

    List.filter_map Fun.id
      [
        (if r > 0 then Some g.%[r - 1; c] else None);
        (if r < g.rows - 1 then Some g.%[r + 1; c] else None);
        (if c > 0 then Some g.%[r; c - 1] else None);
        (if c < g.cols - 1 then Some g.%[r; c + 1] else None);
      ]

  let mapi (func : 'a -> int -> int -> 'a) (g : 'a t) : 'a t =
    {
      g with
      data =
        g.data
        |> Array.mapi (fun r row ->
            Array.mapi (fun c cell -> func cell r c) row);
    }

  let foldi (func : 'acc -> 'a -> int -> int -> 'acc) (acc : 'acc) (g : 'a t) :
      'acc =
    let result, _ =
      Array.fold_left
        (fun (result, r) row ->
          let row_result, _ =
            Array.fold_left
              (fun (row_result, c) cell -> (func row_result cell r c, c + 1))
              (result, 0) row
          in
          (row_result, r + 1))
        (acc, 0) g.data
    in
    result

  let pad_with (value : 'a) (g : 'a t) : 'a t =
    {
      rows = g.rows + 2;
      cols = g.cols + 2;
      data =
        Array.init (g.rows + 2) (fun r ->
            match r with
            | r when r = 0 || r = g.rows + 1 -> Array.make (g.cols + 2) value
            | _ ->
                Array.init (g.cols + 2) (fun c ->
                    match c with
                    | c when c = 0 || c = g.cols + 1 -> value
                    | _ -> g.%[r - 1; c - 1]));
    }

  let ( = ) a b = a.data = b.data
end
