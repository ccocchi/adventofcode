open Core

let read_lines = try
  In_channel.read_lines "data/day6.txt" |> Option.return
with
| Sys_error(_) -> None

module Point = struct
  module T = struct
    type t = int * int [@@deriving compare, sexp_of, of_sexp]
  end

  include T
  include Comparable.Make (T)
end

let add_edge g x y =
  Map.update g x ~f:(function
      | None -> Int.Set.singleton y
      | Some s -> Set.add s y)

let parse lines =
  lines
  |> List.fold ~init:Int.Map.empty ~f:(fun g line ->
         match String.split line ~on:'-' with
         | [ a; rest ] ->
           let a = int_of_string (String.strip a) in
           String.split rest ~on:','
           |> List.fold ~init:g ~f:(fun g b ->
                  let b = Int.of_string (String.strip b) in
                  add_edge (add_edge g a b) b a)
         | _ -> failwith "bad line")

let bfs g start =
  let dist = Hashtbl.create (module Int) in
  let q = Queue.create () in
  Hashtbl.set dist ~key:start ~data:0;
  Queue.enqueue q start;
  while not (Queue.is_empty q) do
    let u = Queue.dequeue_exn q in
    let d = Hashtbl.find_exn dist u in
    Set.iter (Map.find_exn g u) ~f:(fun v ->
        if not (Hashtbl.mem dist v) then begin
          Hashtbl.set dist ~key:v ~data:(d + 1);
          Queue.enqueue q v
        end)
  done;
  dist

let part1 g =
  let corners =
    Map.fold g ~init:[] ~f:(fun ~key ~data acc ->
        if Set.length data = 2 then key :: acc else acc)
  in
  let dists = List.map corners ~f:(bfs g) in
  let score node =
    List.fold dists ~init:0 ~f:(fun m d -> Int.max m (Hashtbl.find_exn d node))
  in
  Map.keys g
  |> List.min_elt ~compare:(fun a b -> Int.compare (score a) (score b))
  |> Option.value_exn

(* let candidates (ax, ay) d =
  List.range (-d) d ~stop:`inclusive
  |> List.concat_map ~f:(fun dx ->
         let dy = d - Int.abs dx in
         (* when dy = 0 the +dy and -dy points coincide *)
         if dy = 0 then [ (ax + dx, ay) ]
         else [ (ax + dx, ay + dy); (ax + dx, ay - dy) ])

let part2 g =
  let cs x y v =
    let dist = bfs g v in
    let d = Hashtbl.find_exn dist 2026 in
    Point.Set.of_list (candidates (x, y) d)
  in
    Set.inter (cs 56 35 3) (Set.inter (cs 47 30 1) (cs 29 59 2)) *)


let local_coords g =
  let corners =
    Map.fold g ~init:[] ~f:(fun ~key ~data acc ->
        if Set.length data = 2 then key :: acc else acc)
  in
  let a = List.hd_exn corners in
  let da = bfs g a in
  let b =
    List.filter corners ~f:(fun c -> c <> a)
    |> List.min_elt ~compare:(fun x y ->
           Int.compare (Hashtbl.find_exn da x) (Hashtbl.find_exn da y))
    |> Option.value_exn
  in
  let db = bfs g b in
  let l = Hashtbl.find_exn da b in
  Map.mapi g ~f:(fun ~key ~data:_ ->
      let x = Hashtbl.find_exn da key and y = Hashtbl.find_exn db key in
      ((x - y + l) / 2, (x + y - l) / 2))

let orientations =
  [ (1, 0, 0, 1); (-1, 0, 0, 1); (1, 0, 0, -1); (-1, 0, 0, -1);
    (0, 1, 1, 0); (0, -1, 1, 0); (0, 1, -1, 0); (0, -1, -1, 0) ]

let apply (a, b, c, d) (x, y) = ((a * x) + (b * y), (c * x) + (d * y))

let place g ~targets id =
  let loc = local_coords g in
  let at i = Map.find_exn loc i in
  let t1 = List.Assoc.find_exn targets 1 ~equal:Int.equal in
  let fits o =
    let ox, oy = apply o (at 1) in
    let tx, ty = t1 in
    let shift (x, y) = (x + tx - ox, y + ty - oy) in
    if List.for_all targets ~f:(fun (i, t) -> Point.equal (shift (apply o (at i))) t)
    then Some (shift (apply o (at id)))
    else None
  in
  List.find_map orientations ~f:fits


let () = match read_lines with
| Some(l) -> (
  let g = parse l
  and targets = [ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)) ] in
  printf "center is %d\n" (part1 g);
  match place g ~targets 2026 with
  | Some (x, y) -> printf "%d,%d\n" x y
  | _ -> print_endline "no orientation fits"
  )
| _ -> printf "No data file found\n"
