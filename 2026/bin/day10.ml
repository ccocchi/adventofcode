open Core

module Point = struct
  module T = struct
    type t = int * int [@@deriving compare, equal, hash, sexp_of, of_sexp]
  end

  include T
  include Comparable.Make (T)
end

(* type dir = Up | Down | Left | Right [@@deriving equal, compare, hash, sexp_of] *)

module Step = struct
  type t = {
    pos: Point.t;
    distance: int
  } [@@deriving equal, hash]

  let compare t1 t2 = Int.compare t1.distance t2.distance
end

module Step2 = struct
  type t = {
    robots: Point.t list;
    h: int;
    distance: int;
  } [@@deriving equal, hash]

  let compare t1 t2 = Int.compare t1.h t2.h
end

module RobotsList = struct
  type t = (int * int) list [@@deriving equal, hash, compare, sexp_of, of_sexp]
end

module Heap = Binary_heap.Make (Step)
module Heap2 = Binary_heap.Make (Step2)

module Region = struct
  type t = {
    tiles: char array array;
    width: int;
    height: int;
  }

  let neighbors (x, y) =
    [(x - 1, y); (x, y + 1); (x + 1, y); (x, y - 1)]

  let neighbors_fn =
    [
      (fun (x, y) -> (x - 1, y));
      (fun (x, y) -> (x, y + 1));
      (fun (x, y) -> (x + 1, y));
      (fun (x, y) -> (x, y - 1))
    ]

  let in_bounds r (x, y) =
    x >= 0 && y >= 0 && x < r.height && y < r.width

  let find_all r e =
    Array.concat_mapi r.tiles ~f:(fun i ary ->
      Array.filter_mapi ary ~f:(fun j c ->
        if Char.equal c e then Some(i, j) else None
      )
    )
    |> Array.to_list

  let _print r =
    printf "%d x %d\n" r.height r.width;
    Array.iter r.tiles ~f:(fun ary ->
      Array.iter ary ~f:(Out_channel.output_char stdout);
      Out_channel.newline stdout
    )
end

let read_lines = try
  In_channel.read_lines "data/day10.txt"
with
| Sys_error(_) -> failwith "no data file found"

let make_regions sl =
  List.group sl ~break:(fun _ s -> String.is_empty s)
  |> List.map ~f:(fun li ->
    let lines = List.filter li ~f:(fun s -> not (String.is_empty s)) in
    let h = List.length lines
    and w = String.length (List.hd_exn lines) in
    let tiles = Array.make_matrix ~dimx:h ~dimy:w '.' in
    List.iteri lines ~f:(fun i s ->
      if (String.is_empty s) then ()
      else
        String.iteri s ~f:(fun j c -> tiles.(i).(j) <- c)
    );
    { Region.tiles = tiles; height = h; width = w }
  )

let find_shelter (region: Region.t) start  =
  let h = Heap.create ~dummy:{ pos = start; distance = 0} 64
  and distances = Array.make_matrix ~dimx:region.height ~dimy:region.width Int.max_value
  in
  let rec inner () =
    if (Heap.is_empty h) then None
    else begin
      let ({ pos; distance }: Step.t) = Heap.pop_minimum h in
      let (x, y) = pos in
      let c = region.tiles.(x).(y) in
      if Char.equal c 'S' then (
        distances.(x).(y) <- distance;
        Some(pos)
      )
      else begin
        if (distance <= distances.(x).(y)) then
          Region.neighbors pos
          |> List.filter ~f:(Region.in_bounds region)
          |> List.filter ~f:(fun (x1, y1) -> not (Char.equal region.tiles.(x1).(y1) '#'))
          |> List.iter ~f:(fun e ->
            let nd = distance + 1 and a, b = e in
            if (nd < distances.(a).(b)) then begin
              distances.(a).(b) <- nd;
              Heap.add h {pos = e; distance = nd}
            end
          );
        inner ()
      end
    end
  in
  Heap.add h { pos = start; distance = 0};
  match inner () with
  | Some((x, y)) -> distances.(x).(y)
  | None -> failwith "no shelter found"

let bfs (region: Region.t) =
  let h = Heap.create ~dummy:{ pos = (0, 0); distance = 0} 64
  and distances = Array.make_matrix ~dimx:region.height ~dimy:region.width Int.max_value in
  let rec inner () =
    if (Heap.is_empty h) then ()
    else begin
      let ({ pos; distance }: Step.t) = Heap.pop_minimum h in
      let (x, y) = pos in
      if (distance <= distances.(x).(y)) then begin
        Region.neighbors pos
          |> List.filter ~f:(Region.in_bounds region)
          |> List.filter ~f:(fun (x1, y1) -> not (Char.equal region.tiles.(x1).(y1) '#'))
          |> List.iter ~f:(fun e ->
            let nd = distance + 1 and a, b = e in
            if (nd < distances.(a).(b)) then begin
              distances.(a).(b) <- nd;
              Heap.add h {pos = e; distance = nd}
            end
          )
      end;
      inner ()
    end
  in
  Region.find_all region 'S'
  |> List.iter ~f:(fun pos ->
    Heap.add h { pos ; distance = 0};
    inner ()
  );
  distances

let heurisitic d robots distances =
  let max = List.map robots ~f:(fun (x, y) -> distances.(x).(y))
    |> List.max_elt ~compare:Int.compare
    |> Option.value_exn
  in
  max + d

let broadcast (region: Region.t) =
  let distances = bfs region
  and h = Heap2.create ~dummy:{ robots = [(0, 0)]; distance = 0; h = 0} 64
  and seen = Hashtbl.create (module RobotsList)
  in
  let rec inner () =
    if (Heap2.is_empty h) then None
    else begin
      let ({ robots; distance; _}: Step2.t) = Heap2.pop_minimum h in
      match Hashtbl.add seen ~key:robots ~data:1 with
      | `Duplicate -> inner ()
      | `Ok -> begin
        if (List.for_all robots ~f:(fun (x, y) -> Char.equal region.tiles.(x).(y) 'S')) then Some(distance)
        else begin
          Region.neighbors_fn
          |> List.iter ~f:(fun fn ->
            let new_robots = List.map robots ~f:(fun r ->
              let (nx, ny) = fn(r) in
              if not (Region.in_bounds region (nx, ny)) || Char.equal region.tiles.(nx).(ny) '#' then r
              else (nx, ny)
            )
            and nd = distance + 1
            in
            if not (Hashtbl.mem seen new_robots) then
              Heap2.add h { robots = new_robots; distance = nd; h = (heurisitic nd new_robots distances) }
          );
          inner ()
        end
      end
    end
  in
  let robots = Region.find_all region '@' in
  Heap2.add h { robots; distance = 0; h = 0};
  match inner () with
  | Some(i) -> i
  | None -> failwith "no shelter found"

let () =
  let regions = read_lines |> make_regions in
  let part1 =
    regions
    |> List.map ~f:(fun r ->
      let robots = Region.find_all r '@' in
      List.map robots ~f:(fun pos -> find_shelter r pos)
      |> List.reduce_exn ~f:Int.(+)
    )
    |> List.reduce_exn ~f:Int.( * )
  and part2 =
    regions
    |> List.map ~f:broadcast
    |> List.reduce_exn ~f:Int.( * )
  in
  printf "part1: %d\n" part1;
  printf "part2: %d\n" part2
