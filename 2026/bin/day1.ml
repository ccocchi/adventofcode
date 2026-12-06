open Core

let read_lines = try
  In_channel.read_lines "data/day1.txt" |> Option.return
with
| Sys_error(_) -> None

let () = match read_lines with
| Some(l) ->
  let sorted = List.map l ~f:int_of_string
    |> List.sort_and_group ~compare:Int.compare
    |> List.sort ~compare:(fun a b -> (Int.compare (List.length a) (List.length b)))
    (* |> List.rev *)
  in
  List.take sorted 3
  |> List.map ~f:List.hd_exn
  |> List.reduce_exn ~f:(fun a b -> a * b)
  |> printf "result is %d\n"
| _ -> printf "No data file found\n"
