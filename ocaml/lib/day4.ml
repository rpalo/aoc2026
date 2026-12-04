let trim_qmarks word =
  word
  |> String.drop_first_while (fun c -> c == '?')
  |> String.drop_last_while (fun c -> c == '?')

let rec compare word prefix =
  match (word, Queue.take_opt prefix) with
  | [], _ | _, None -> true
  | a :: rest, Some b -> (
      match (a, b) with
      | '?', _ ->
          compare rest
            (Queue.add b prefix;
             prefix)
      | c, '?' ->
          compare rest
            (Queue.add c prefix;
             prefix)
      | a, b when a = b ->
          compare rest
            (Queue.add b prefix;
             prefix)
      | _ -> false)

let try_incremental word =
  let trimmed = trim_qmarks word in
  if String.length trimmed = 0 then 1
  else
    let chars = trimmed |> String.to_seq |> List.of_seq in
    let rec loop prefix_size =
      if prefix_size > List.length chars then 0
      else
        let prefix =
          chars |> List.to_seq |> Seq.take prefix_size |> Queue.of_seq
        in
        if compare chars prefix then prefix_size else loop (prefix_size + 1)
    in
    loop 1

let part1 () =
  In_channel.with_open_text "../data/day4.txt" (fun ic ->
      In_channel.fold_lines
        (fun acc line ->
          let prefix_size = try_incremental line in
          if prefix_size = 0 then failwith "Failed!" else acc + prefix_size)
        0 ic)

let part2 () =
  let text =
    In_channel.with_open_text "../data/day4.txt" In_channel.input_all
  in
  let cleared = String.replace_all ~sub:"\n" ~by:"" text in
  try_incremental cleared

let main () =
  Printf.printf "Day4\n=====\nPart 1: %d\nPart 2: %d\n" (part1 ()) (part2 ())

let () =
  assert (try_incremental "rgbrgbrgbrgb" = 3);
  assert (try_incremental "?r?????" = 1);
  assert (try_incremental "??????" = 1);
  assert (try_incremental "??rg??" = 2);
  assert (try_incremental "??rg?g" = 2);
  assert (try_incremental "r??rg??" = 3);
  assert (try_incremental "?rv" = 2);
  assert (try_incremental "o??v???y" = 5);
  assert (try_incremental "??bg?v??" = 4);
  assert (try_incremental "bbbbbbb" = 1)
