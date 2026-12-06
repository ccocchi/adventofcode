open Core

module Button = struct
  type t =
    | ONE_BECOME_NINE
    | ZERO_BECOME_NINE
    | OCT
    | TIMES_NINE
    | THREE
    | BKSP
    | DIV_TWO
    | TIMES_EIGHT
    | SEVEN

  let int_to_oct (n: int): int =
    let rec inner v acc = match (v / 8, Int.rem v 8) with
    | (0, r) -> r :: acc
    | (q, r) -> inner q (r :: acc)
    in
    inner n []
    |> List.rev
    |> List.foldi ~init:0 ~f:(fun i acc x -> acc + (Int.pow 10 i) * x)

  let handle (button: t) (value: int) = match button with
  | THREE -> value * 10 + 3
  | SEVEN -> value * 10 + 7
  | TIMES_EIGHT -> value * 8
  | TIMES_NINE -> value * 9
  | DIV_TWO -> value / 2
  | BKSP -> value / 10
  | ONE_BECOME_NINE ->
    string_of_int value
    |> String.substr_replace_all ~pattern: "1" ~with_:"9"
    |> int_of_string
  | ZERO_BECOME_NINE ->
    string_of_int value
    |> String.substr_replace_all ~pattern: "0" ~with_:"9"
    |> int_of_string
  | OCT -> int_to_oct value
end

let buttons = [
  Button.ONE_BECOME_NINE;
  Button.ZERO_BECOME_NINE;
  Button.OCT;
  Button.TIMES_NINE;
  Button.THREE;
  Button.BKSP;
  Button.DIV_TWO;
  Button.TIMES_EIGHT;
  Button.SEVEN
]

let part1 =
  let rec inner acc n = match n with
  | 3 -> acc
  | _ ->
    let values = List.concat_map acc ~f:(fun v ->
      List.map buttons ~f:(fun b -> Button.handle b v)
    )
    in
  inner values (n + 1)
  in
  inner [0] 0
  |> List.stable_dedup ~compare:Int.compare
  |> List.reduce_exn ~f:Int.(+)

let part2 =
  let rec inner acc seen =
    let values =
      List.concat_map acc ~f:(fun v -> List.map buttons ~f:(fun b -> Button.handle b v))
      |> List.filter ~f:(fun x -> x <= 9999)
      |> List.filter ~f:(fun x -> not (Set.mem seen x))
    in
    match values with
    | [] -> seen
    | _ -> inner values (List.fold values ~init:seen ~f:Set.add)

  in
  inner [0] Int.Set.empty
  |> Set.to_list
  |> List.reduce_exn ~f:Int.(+)

let () =
  printf "part1: %d\n" (part1);
  printf "part2: %d\n" (part2);
