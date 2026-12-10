let day = 1

module IntMap = Map.Make (Int)

type t = (int * int) list

let update_freq map key =
  IntMap.update key (function None -> Some 1 | Some n -> Some (n + 1)) map

let parse_input (input : string) : t =
  input |> String.trim |> String.split_on_char '\n' |> List.map int_of_string
  |> List.fold_left update_freq IntMap.empty
  |> IntMap.bindings

let first_3_product = function
  | (k1, _) :: (k2, _) :: (k3, _) :: _ ->
      k1 * k2 * k3
  | _ ->
      failwith "Expected at least 3 distinct IDs"

let solve ~compare_counts input =
  input
  |> List.sort (fun (_, count1) (_, count2) -> compare_counts count1 count2)
  |> first_3_product |> Int.to_string

let part1 (input : t) : string =
  solve ~compare_counts:(Fun.flip Int.compare) input

let part2 (input : t) : string = solve ~compare_counts:Int.compare input
