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

  let _to_string = function
  | Between(a, b, c) -> a ^ " is between " ^ b ^ " and " ^ c
  | _ -> failwith "no"
end

module Tu = struct
  module T = struct
    type t = string * string [@@deriving sexp_of, of_sexp]

    let normalize (a, b) = if (String.compare a b) > 0 then (a, b) else (b, a)
    let compare x y = [%compare: string * string] (normalize x) (normalize y)
  end

  include T
  include Comparable.Make (T)
end

let read_lines = try
  In_channel.read_lines "data/day7.txt" |> Option.return
with
| Sys_error(_) -> None


let parse_lines = match read_lines with
| Some(l) -> List.map l ~f:Line.of_string
| _ -> failwith "No data file found\n"

let verify_link (line: Line.t) ~find ~update = match line with
| From(node, x, y, other) ->
  begin
    match (find node, find other) with
    | (None, Some((x1, y1))) ->
      update ~key:node ~data:(x1 + x, y1 + y);
      None
    | (Some((x1, y1)), None) ->
      update ~key:other ~data:(x1 - x, y1 - y);
      None
    | (None, None) -> Some(line)
    | _ -> None
  end
| Between(node, left, right) ->
  begin
    match (find node, find left, find right) with
    | (None, Some(x1, y1), Some(x2, y2)) ->
      update ~key:node ~data:((x1 + x2) / 2, (y1 + y2) / 2);
      None
    | (Some(x1, y1), None, Some(x2, y2)) ->
      update ~key:left ~data:(x1 * 2 - x2, y1 * 2 - y2);
      None
    | (Some(x1, y1), Some(x2, y2), None) ->
      update ~key:right ~data:(x1 * 2 - x2, y1 * 2 - y2);
      None
    | _ -> Some(line)
  end
| _ -> None

let aliases (list: Line.t list) =
  List.fold list ~init:Tu.Map.empty ~f:(fun set l -> match l with
  | Between(a, b, c) ->
    [((a, b), c); ((a, c), b); ((b, c), a)]
    |> List.fold ~init:set ~f:(fun acc (k, v) -> Map.add_multi acc ~key:k ~data:v)
  | _ -> set
  )

let find (list: Line.t list) target =
  let positions = Hashtbl.create (module String)
  and _ = aliases list
  in
  let _find = Hashtbl.find positions
  and _update ~key ~data = Hashtbl.set positions ~key ~data;
  and links = List.fold list ~init:[] ~f:(fun m l -> match l with
  | At(node, x, y) -> Hashtbl.set positions ~key:node ~data:(x, y); m
  | _ -> l :: m
  ) in
  let lkn = ref links in
  while not (Hashtbl.mem positions target) do
    let before = Hashtbl.length positions in
    lkn := List.filter_map !lkn ~f:(fun l -> verify_link l ~find:_find ~update:_update);
    (* propagate aliases positions *)
    if Hashtbl.length positions = before then
      failwith ("no progress: " ^ (string_of_int before))
  done;
  Hashtbl.find_exn positions target

let () =
  let lines = parse_lines in
  let (x1, y1) = find lines "SHOVEL"
  in
  printf "shovel is at (%d, %d)\n" x1 y1

