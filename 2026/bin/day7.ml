open Core

module Line = struct
  type t =
    Between of (string * string * string)
    | At of (string * int * int)
    | From of (string * int * int * string)

  let re_between = Re.compile (Re.Posix.re "^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$")
  let re_is_at = Re.compile (Re.Posix.re "^([A-Z]+) is at ([0-9]+),([0-9]+)$")
  let re_is_from = Re.compile (Re.Posix.re "^([A-Z]+) is ([-+0-9]+),([-+0-9]+) from ([A-Z]+)$")

  let of_string (s: string): t =
    match Re.exec_opt re_between s with
    | Some(g) ->
      let groups = Re.Group.all(g) in Between(groups.(1), groups.(2), groups.(3))
    | None ->
      match Re.exec_opt re_is_at s with
      | Some(g) ->
        let groups = Re.Group.all(g) in
        At(groups.(1), int_of_string groups.(2), int_of_string groups.(3))
      | None ->
        match Re.exec_opt re_is_from s with
        | Some(g) ->
          let groups = Re.Group.all(g) in
          From(groups.(1), int_of_string groups.(2), int_of_string groups.(3), groups.(4))
        | _ -> failwith "invalid line"
end

let read_lines = try
  In_channel.read_lines "data/day7.txt" |> Option.return
with
| Sys_error(_) -> None


let parse_lines = match read_lines with
| Some(l) -> List.map l ~f:Line.of_string
| _ -> failwith "No data file found\n"

let part1 (list: Line.t list) =
  let positions = Hashtbl.create (module String) in
  let links = List.fold list ~init:String.Map.empty ~f:(fun m l -> match l with
  | At(node, x, y) -> Hashtbl.set positions ~key:node ~data:(x, y); m
  | Between(node, _, _) ->
    (match Map.add m ~key:node ~data:l with | `Ok(nm) -> nm | _ -> m)
  | From(node, _, _, _) ->
    (match Map.add m ~key:node ~data:l with | `Ok(nm) -> nm | _ -> m)
  ) in
  let lkn = ref links in
  while not (Hashtbl.mem positions "SHOVEL") do
    let updated_links = Map.fold !lkn ~init:!lkn ~f:(fun ~key ~data acc -> match data with
    | From(_, x, y, other) -> (match Hashtbl.find positions other with
      | Some((x1, y1)) -> (
          Hashtbl.set positions ~key ~data:(x1 + x, y1 + y);
          Map.remove acc key
        )
      | None -> acc)
    | Between(_, left, right) ->
      (
        match (Hashtbl.find positions left, Hashtbl.find positions right) with
        | (Some(x1, y1), Some(x2, y2)) -> (
          Hashtbl.set positions ~key ~data:((x1 + x2) / 2, (y1 + y2) / 2);
          Map.remove acc key
        )
        | _ -> acc
      )
    | _ -> acc
    )
    in
    printf "updated link size: %d\n" (Map.length updated_links);
    lkn := updated_links
  done;
  Hashtbl.find_exn positions "SHOVEL"

let () =
  let lines = parse_lines in
  let (x1, y1) = part1 lines in
  printf "shovel is at (%d, %d)\n" x1 y1

