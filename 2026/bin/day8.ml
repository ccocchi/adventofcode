open Core

(* let part1 =
  let start = 1316 and length = 16
  in
  let rec inner str n =
    if ((String.length str) > start + length) then
      begin
        printf "k = %d\n" n;
        String.slice str (start - 1) (start + length - 1)
      end
    else
      let pos = n - 1 in
      inner (str ^ String.rev (String.slice str pos (2 * n - 1))) (n + 1)
  in
  inner seed 0 *)

let min_k n =
  if n <= 0 then 0
  else Int.of_float (Float.round_up ((Float.sqrt (Float.of_int (1 + 8 * n)) -. 1.) /. 2.))

let locate n =
  let k = min_k n in
  let offset = n - (k - 1) * k / 2 in   (* 1-based, in 1..k *)
  (k, offset)

let letter s n =
  let l = String.length s in
  let rec inner pos =
    (* printf "pos = %d\n" pos; *)
    if (pos <= l) then String.nget s (pos - 1)
    else
      let (k, offset) = locate (pos - l) in
      (* printf "k = %d\n" k;
      printf "offset = %d\n" offset; *)
      inner (2 * k - offset)
  in
  inner n

let part2 seed start length =
  let rec inner acc offset =
    if (offset < start) then acc
    else
      inner (letter seed offset :: acc) (offset - 1)
  in
  inner [] (start + length - 1)
  |> String.of_list

let () =
  let seed = "bvprqkfh" in
  printf "password is %s\n" (part2 seed 1316 16);
  printf "password is %s\n" (part2 seed 100000000001316 16);
