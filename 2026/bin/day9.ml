open Core

let read_lines = try
  In_channel.read_lines "data/day9.txt" |> Option.return
with
| Sys_error(_) -> None

module Point = struct
  module T = struct
    type t = int * int [@@deriving compare, equal, hash, sexp_of, of_sexp]
  end

  (* let squared_distance (x1, y1) (x2, y2) =
    let dx = x1 - x2 and dy = y1 - y2 in
      (dx * dx) + (dy * dy) *)

  include T
  include Comparable.Make (T)
end

module Junction = struct
  type t =
    Obs |
    Vertical |
    Horizontal |
    BottomRight |
    BottomLeft |
    TopLeft |
    TopRight |
    Empty [@@deriving compare, equal]

  let bottom_open = function
  | Vertical
  | BottomLeft
  | BottomRight -> true
  | _ -> false

  let left_open = function
  | Horizontal
  | BottomLeft
  | TopLeft -> true
  | _ -> false

  let top_open = function
  | Vertical
  | TopRight
  | TopLeft -> true
  | _ -> false

  let right_open = function
  | Horizontal
  | BottomRight
  | TopRight -> true
  | _ -> false

  let is_empty = function
  | Empty -> true
  | _ -> false

  (* let cross2 x y =
    [
      ((x - 1, y), (x, y + 1), TopRight);
      ((x - 1, y), (x, y - 1), TopLeft);
      ((x + 1, y), (x, y + 1), BottomRight);
      ((x + 1, y), (x, y - 1), BottomLeft);
      ((x - 1, y), (x + 1, y), Vertical);
      ((x, y - 1), (x, y + 1), Horizontal);
    ] *)

  let neighbors x y =
    [(x - 1, y); (x, y + 1); (x + 1, y); (x, y - 1)]

  let cross_methods = [
    bottom_open; left_open; top_open; right_open
  ]

  let of_char = function
  | '#' -> Obs
  | '|' -> Vertical
  | '-' -> Horizontal
  | 'F' -> BottomRight
  | '7' -> BottomLeft
  | 'L' -> TopRight
  | 'J' -> TopLeft
  | '.' -> Empty
  | c -> failwith ("invalid junction " ^ (String.of_char c))

  let to_char = function
  | Obs -> '#'
  | Vertical -> '|'
  | Horizontal -> '-'
  | BottomRight -> 'F'
  | BottomLeft -> '7'
  | TopRight -> 'L'
  | TopLeft -> 'J'
  | Empty -> '.'

  let to_int = function
  | Vertical -> 2
  | Horizontal -> 3
  | BottomRight -> 5
  | BottomLeft -> 7
  | TopRight ->  11
  | TopLeft -> 13
  | _ -> 0
end

let parse = match read_lines with
| Some(l) ->
  let positions = Hashtbl.create (module Point) in
  List.iteri l ~f:(fun i s ->
    String.to_array s
    |> Array.iteri ~f:(fun j c -> Hashtbl.set positions ~key:(i,j) ~data:(Junction.of_char c)
    )
  );
  (List.length l, String.length (List.hd_exn l), positions)
| _ -> failwith "No data file found\n"

(* let repair_slot x y positions =
  Junction.cross2 x y
  |> List.filter_map ~f:(fun (pos1, pos2, j) ->
    let (opt1, opt2) = (Hashtbl.find positions pos1, Hashtbl.find positions pos2) in
    match j with
    | TopRight -> begin
      match (opt1, opt2) with
      | (Some(j1), Some(j2)) ->
        if Junction.bottom_open(j1) && Junction.left_open(j2) then Some(j) else None
      | _ -> None
    end
    | TopLeft -> begin
      match (opt1, opt2) with
      | (Some(j1), Some(j2)) ->
        if Junction.bottom_open(j1) && Junction.right_open(j2) then Some(j) else None
      | _ -> None
    end
    | BottomLeft -> begin
      match (opt1, opt2) with
      | (Some(j1), Some(j2)) ->
        if Junction.top_open(j1) && Junction.right_open(j2) then Some(j) else None
      | _ -> None
    end
    | BottomRight -> begin
      match (opt1, opt2) with
      | (Some(j1), Some(j2)) ->
        if Junction.top_open(j1) && Junction.left_open(j2) then Some(j) else None
      | _ -> None
    end
    | Horizontal -> begin
      match (opt1, opt2) with
      | (Some(j1), Some(j2)) ->
        (* if (x = 0 && y = 1) then begin
          printf "left is %c, right is %c\n" (Junction.to_char j1) (Junction.to_char j2);
          printf "left is %b, right is %b\n" (Junction.right_open j1 ) (Junction.left_open j2)
        end; *)
        if Junction.right_open(j1) && Junction.left_open(j2) then Some(j) else None
      | _ -> None
    end
    | Vertical -> begin
      match (opt1, opt2) with
      | (Some(j1), Some(j2)) ->
        if Junction.bottom_open(j1) && Junction.top_open(j2) then Some(j) else None
      | _ -> None
    end
    | _ -> None
  ) *)

let repair_slot2 x y positions ~fs =
  Junction.neighbors x y
  |> List.map ~f:(Hashtbl.find positions)
  |> function
  | l when (List.length l) = 4 -> begin
    List.zip_exn l fs
    |> List.map ~f:(function
      | (Some(j), p) -> p(j)
      | _ -> false
    )
    |> function
    | [true; true; false; false] -> Some(Junction.TopRight)
    | [false; true; true; false] -> Some(Junction.BottomRight)
    | [false; false; true; true] -> Some(Junction.BottomLeft)
    | [true; false; false; true] -> Some(Junction.TopLeft)
    | [true; false; true; false] -> Some(Junction.Vertical)
    | [false; true; false; true] -> Some(Junction.Horizontal)
    | _ -> None
  end
  | _ -> failwith "not enough neighbors"

let repair height width positions =
  Hashtbl.set positions ~key:(0, 0) ~data: Junction.BottomRight;
  Hashtbl.set positions ~key:(0, width - 1) ~data: Junction.BottomLeft;
  Hashtbl.set positions ~key:(height - 1, width - 1) ~data: Junction.TopLeft;
  Hashtbl.set positions ~key:(height - 1, 0) ~data: Junction.TopRight;
  let rec process l = match l with
  | [] -> ()
  | (x, y) :: rest -> begin
    match repair_slot2 x y positions ~fs:(Junction.cross_methods) with
    | Some(j) -> begin
      Hashtbl.set positions ~key:(x, y) ~data:j;
      let empty_neighbors = Junction.neighbors x y
        |> List.filter ~f:(fun e ->
          match Hashtbl.find positions e with
          | Some(k) -> Junction.is_empty k
          | _ -> false
          )
      in
      process (empty_neighbors @ rest)
    end
    | None -> begin
      let fs = List.map Junction.cross_methods ~f:(fun x -> (fun e -> x(e) || Junction.is_empty e)) in
      match repair_slot2 x y positions ~fs with
      | Some(j) -> begin
        Hashtbl.set positions ~key:(x, y) ~data:j;
        let empty_neighbors = Junction.neighbors x y
          |> List.filter ~f:(fun e ->
            match Hashtbl.find positions e with
            | Some(k) -> Junction.is_empty k
            | _ -> false
            )
        in
        process (empty_neighbors @ rest)
      end
      | None -> process rest
    end
  end
  in
  Hashtbl.to_alist positions
  |> List.filter_map ~f:(fun (pos, j) -> match j with
    | Junction.Empty -> Some(pos)
    | _ -> None
  )
  |> process

let calc positions =
  Hashtbl.fold positions ~init:0 ~f:(fun ~key ~data acc ->
    let (x, y) = key and base = Junction.to_int data in
    acc + (base * (1 + x + (y * 1000)))
  )

let _print height width positions =
  for i = 0 to height - 1 do
    for j = 0 to width - 1 do
      let e = Hashtbl.find_exn positions (i, j) in
        Out_channel.output_char stdout (Junction.to_char e)
    done;
    Out_channel.newline stdout
  done;
  Out_channel.newline stdout

let () =
  let (h, w, p) = parse in
  repair h w p;
  _print h w p;
  printf "cost = %d\n" (calc p)
