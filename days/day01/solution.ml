let day = 1

type t = int list

module IntMap = Map.Make (Int)

let parse_input (input : string) : t =
  String.trim input |> String.split_on_char '\n' |> List.map int_of_string

let update_freq map key =
  IntMap.update key (function None -> Some 1 | Some n -> Some (n + 1)) map

let first_3_product = function
  | (k1, _) :: (k2, _) :: (k3, _) :: _ ->
      k1 * k2 * k3
  | _ ->
      failwith "Expected at least 3 distinct IDs"

let part1 (input : t) : string =
  List.fold_left update_freq IntMap.empty input
  |> IntMap.bindings
  |> List.sort (fun (_, count1) (_, count2) -> Int.compare count2 count1)
  |> first_3_product |> Int.to_string

let part2 (input : t) : string =
  List.fold_left update_freq IntMap.empty input
  |> IntMap.bindings
  |> List.sort (fun (_, count1) (_, count2) -> Int.compare count1 count2)
  |> first_3_product |> Int.to_string
