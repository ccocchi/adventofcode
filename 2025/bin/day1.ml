open Core

let read_lines = try
  In_channel.read_lines "../data/day1" |> Option.return
with
| Sys_error(_) -> None

let () = match read_lines with
| Some(l) -> List.length l |> printf "Data found with %d lines\n"
| _ -> printf "No data file found\n"
