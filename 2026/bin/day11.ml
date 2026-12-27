open Core

let read_lines = try
  In_channel.read_lines "data/day11.txt"
with
| Sys_error(_) -> failwith "data file not found"

let is_greater from reg = reg > from

let is_lower from reg = reg < from

let add value reg = reg + value

let sub value reg = value - reg

let parse_lines lines =
  let re_add = Re.compile (Re.Perl.re "^acc = acc \\+ ([-0-9]+)(?: if acc (<|>) ([-0-9]+))?$")
  and re_sub = Re.compile (Re.Perl.re "^acc = ([-0-9]+) - acc(?: if acc (<|>) ([-0-9]+))?$")
  and translate g fn =
    let groups = Re.Group.all(g) in
    let value = int_of_string (groups.(1))
    and sym = groups.(2) in
    let left = fn value in
    if String.is_empty sym then (left, None)
    else
    let comp_value = int_of_string(groups.(3)) in
    if String.equal sym "<" then (left, Some(is_lower comp_value))
    else (left, Some(is_greater comp_value))
  in
  List.map lines ~f:(fun s ->
    match Re.exec_opt re_add s with
    | Some(g) -> translate g add
    | None -> begin
      match Re.exec_opt re_sub s with
      | Some(g) -> translate g sub
      | None -> failwith "line not matching"
    end
  )

let exec reg (fn, condition) =
  (* printf "%d\n" reg; *)
  match condition with
| None -> fn reg
| Some(c) when c reg -> fn reg
| _ -> reg

let _print_list l =
  List.iter l ~f:(fun x -> printf "%d, " x);
  Out_channel.newline stdout

module D = Diet.Int
module I = D.Interval

type op = Add of int | Reflect of int          (* acc+X  |  X-acc *)
type cmp = Gt | Lt
type instr = { op: op; guard: (cmp * int) option }

(* "Infinity" bounds, kept far from max_int so shifts can't overflow. *)
let lo_b = -(1 lsl 61)
let hi_b = 1 lsl 61

let range lo hi = D.add (I.make lo hi) D.empty

let guard_set cmp c =
  match cmp with
  | Gt -> range (c + 1) hi_b
  | Lt -> range lo_b (c - 1)

let map_intervals f s =
  D.fold (fun iv acc -> D.add (f iv) acc) s D.empty

let shift d s =
  map_intervals (fun iv -> I.make (I.x iv + d) (I.y iv + d)) s

let reflect c s =
  map_intervals (fun iv -> I.make (c - I.y iv) (c - I.x iv)) s

let step s { op; guard } =
  let ran = match op with
    | Add x -> shift (-x) s
    | Reflect x -> reflect x s in
  match guard with
  | None -> ran
  | Some (cmp, c) ->
    let g = guard_set cmp c in
    D.union (D.inter ran g) (D.diff s g)

let solve instrs target =
  List.fold ~init:(range target target) ~f:step (List.rev instrs)
  |> D.cardinal

let instructions lines =
  let re_add = Re.compile (Re.Perl.re "^acc = acc \\+ ([-0-9]+)(?: if acc (<|>) ([-0-9]+))?$")
  and re_sub = Re.compile (Re.Perl.re "^acc = ([-0-9]+) - acc(?: if acc (<|>) ([-0-9]+))?$")
  and guard groups =
    let sym = groups.(2) in
    if String.is_empty sym then None
    else
    let comp_value = int_of_string(groups.(3)) in
    if String.equal sym "<" then Some((Lt, comp_value))
    else Some((Gt, comp_value))
  in
  List.map lines ~f:(fun s ->
    match Re.exec_opt re_add s with
    | Some(g) ->
      let groups = Re.Group.all(g) in
      let value = int_of_string (groups.(1)) in
      { op = Add(value); guard = (guard groups)}
    | None -> begin
      match Re.exec_opt re_sub s with
      | Some(g) ->
        let groups = Re.Group.all(g) in
        let value = int_of_string (groups.(1)) in
        { op = Reflect(value); guard = (guard groups)}
      | None -> failwith "line not matching"
    end
  )

let () =
  let lines = read_lines in
  let program = parse_lines lines
  and instrs = instructions lines
  in
  printf "part1 = %d\n" (List.fold program ~init:2026 ~f:exec);
  printf "part2 = %d\n" (solve instrs 2026)

