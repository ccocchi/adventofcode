open Core

let read_lines = try
  In_channel.read_lines "data/day2.txt" |> Option.return
with
| Sys_error(_) -> None

let distance (start: char) (finish: char) =
  let indexes c = match c with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "invalid program"
  in
  let startIdx = indexes start
  and endIdx = indexes finish
  in
  if (endIdx > startIdx) then endIdx - startIdx
  else 6 - startIdx + endIdx

let parse_lines = match read_lines with
| Some(l) ->
  l |> List.hd_exn |> String.to_list
| _ -> failwith "No data file found\n"

let part1 (program: char list) =
  let rec inner l curr acc = match l with
  | [] -> acc
  | v :: tail -> inner tail v (acc + (distance curr v))
in
inner program 'r' 0

let count_chars (l : char list) : int Char.Map.t =
  List.fold l ~init:Char.Map.empty ~f:(fun acc c ->
      Map.update acc c ~f:(function None -> 1 | Some n -> n + 1))

let part2 (program: char list) =
  let mapping = count_chars program in
  let rec inner l curr acc = match l with
  | [] -> acc
  | c :: cs -> match Map.find mapping c with
    | None -> inner cs curr acc
    | Some(n) -> inner cs c (acc + (n * 6) - 6 + (distance curr c))
  in
  inner ['r';'v';'b';'g';'y';'o'] 'r' 0


let () =
  let program = parse_lines in
  printf "distance is %d\n" (part1 program);
  printf "max distance is %d\n" (part2 program)
