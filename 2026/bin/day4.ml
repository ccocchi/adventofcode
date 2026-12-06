open Core

let read_lines = try
  In_channel.read_lines "data/day4.txt" |> Option.return
with
| Sys_error(_) -> None

(* let match_char (char_from_string: char) (pattern: char) =
  Char.equal char_from_string '?' || Char.equal char_from_string pattern

let can_print (str: char list) (pattern: char list) =
  Sequence.zip (Sequence.of_list str) (Sequence.cycle_list_exn pattern)
  |> Sequence.to_list
  |> List.for_all ~f:(fun ((a, b)) -> match_char a b)

let build_pattern (str : char list) (available : char list) : char list list =
  List.fold_right str ~init:[ [] ] ~f:(fun c suffixes ->
    let choices = if Char.equal c '?' then available else [ c ] in
    List.concat_map choices ~f:(fun x ->
        List.map suffixes ~f:(fun rest -> x :: rest)))

let next_patterns l n =
  let prefix = List.take l n in
  if not (List.mem prefix '?' ~equal:Char.equal)
  then [ prefix ]
  else begin
    let available =
      l
      |> List.filter ~f:(fun c -> not (Char.equal c '?'))
      |> List.dedup_and_sort ~compare:Char.compare
    in
    if n < List.length available then [] else build_pattern prefix available
  end

let min_sequences str =
  let to_test = String.to_list str in
  let len = List.length to_test in
  if List.for_all to_test ~f:(Char.equal '?') then 1
  else
    List.range 1 len ~stop:`inclusive
    |> List.find ~f:(fun n ->
           List.exists (next_patterns to_test n) ~f:(fun p -> can_print to_test p))
    |> Option.value ~default:len *)

(* Returns the slots if period n is consistent, None otherwise *)
let slots_for str n =
  let slots = Array.create ~len:n '?' in
  let ok =
    String.foldi str ~init:true ~f:(fun i ok c ->
        if (not ok) || Char.equal c '?' then ok
        else begin
          let j = i mod n in
          if Char.equal slots.(j) '?' then (slots.(j) <- c; true)
          else Char.equal slots.(j) c
        end)
  in
  if ok then Some slots else None

let min_sequences_optimized str =
  let len = String.length str in
  if len = 0 then 0
  else
    List.range 1 len ~stop:`inclusive
    |> List.find ~f:(fun n -> Option.is_some (slots_for str n))
    |> Option.value ~default:len

let () = match read_lines with
| Some(l) ->
  List.fold l ~init:0 ~f: (fun acc str -> acc + min_sequences_optimized str)
  |> printf "minimum sequences: %d\n";
  String.concat l |> min_sequences_optimized |> printf "min sequences: %d\n"

| _ -> printf "No data file found\n"
