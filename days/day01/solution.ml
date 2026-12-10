let day = 1

type t = int list

module IntMap = Map.Make (Int)

let parse_input (input : string) : t =
  String.trim input |> String.split_on_char '\n' |> List.map int_of_string

let part1 (input : t) : string =
  let update map key =
    map
    |> IntMap.update key (function None -> Some 1 | Some n -> Some (n + 1))
  in
  let most_common = function
    | (k1, _) :: (k2, _) :: (k3, _) :: _ ->
        k1 * k2 * k3
    | _ ->
        failwith "Expected at least 3 distinct IDs"
  in
  List.fold_left update IntMap.empty input
  |> IntMap.bindings
  |> List.sort (fun (_, count1) (_, count2) -> Int.compare count2 count1)
  |> most_common |> Int.to_string

let part2 (input : t) : string = List.length input |> Int.to_string
