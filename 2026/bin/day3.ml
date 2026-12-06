open Core

module Point = struct
  module T = struct
    type t = int * int [@@deriving compare, sexp_of, of_sexp]
  end

  (* let squared_distance (x1, y1) (x2, y2) =
    let dx = x1 - x2 and dy = y1 - y2 in
      (dx * dx) + (dy * dy) *)

  include T
  include Comparable.Make (T)
end

let read_lines = try
  In_channel.read_lines "data/day3.txt" |> Option.return
with
| Sys_error(_) -> None

let parse_lines = match read_lines with
  | Some(lines) ->
    List.mapi lines ~f:(fun i l ->
      String.to_list l |> List.filter_mapi ~f:(fun j c -> match c with
      | '#' -> Some((i, j))
      | _ -> None
    )
  )
  | _ -> failwith "No data file found\n"

let part1 (lines: Point.t list list) (points: Point.Set.t) =
  let rec inner l acc = match l with
  | [] -> acc
  | (x, y) :: tail ->
    let n = List.count tail ~f:(fun (_, y2) ->
      let x2 = x + (y2 - y) in
      Set.mem points (x2, y) && Set.mem points (x2, y2)
    )
    in
    inner tail (acc + n)
  in
  List.fold lines ~init:0 ~f:(fun acc l -> acc + inner l 0)

let rec fold_pairs l ~init ~f =
  match l with
  | [] -> init
  | x :: rest ->
    let acc = List.fold rest ~init ~f:(fun acc y -> f acc x y) in
    fold_pairs rest ~init:acc ~f

let other_corners (ax, ay) (bx, by) =
  let dx = bx - ax and dy = by - ay in
  [ ((bx - dy, by + dx), (ax - dy, ay + dx));
    ((bx + dy, by - dx), (ax + dy, ay - dx)) ]

let part2 list points =
  let total =
    fold_pairs list ~init:0 ~f:(fun acc a b ->
        List.count (other_corners a b) ~f:(fun (c, d) ->
            Set.mem points c && Set.mem points d)
        + acc)
  in
  total / 4

let () =
  let lines = parse_lines in
  let list = (List.concat lines) in
  let points = Point.Set.of_list list in
  printf "number of squares: %d\n" (part1 lines points);
  printf "number of rotated squares %d\n" (part2 list points)
