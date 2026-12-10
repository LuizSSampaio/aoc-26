let day = 2

type state = Red | Orange | Yellow | Green | Blue | Violet

let state_to_int = function
  | Red ->
      0
  | Orange ->
      1
  | Yellow ->
      2
  | Green ->
      3
  | Blue ->
      4
  | Violet ->
      5

let char_to_state = function
  | 'r' ->
      Red
  | 'o' ->
      Orange
  | 'y' ->
      Yellow
  | 'g' ->
      Green
  | 'b' ->
      Blue
  | 'v' ->
      Violet
  | ch ->
      failwith (Printf.sprintf "Unexpected char: %c" ch)

let step current next =
  let current = state_to_int current in
  let next = state_to_int next in
  ((next - current + 5) mod 6) + 1

type t = state list

let parse_input (input : string) : t =
  input |> String.trim |> String.to_seq |> Seq.map char_to_state |> List.of_seq

let part1 (input : t) : string =
  input
  |> List.fold_left
       (fun (current, total) next -> (next, total + step current next))
       (Red, 0)
  |> snd |> Int.to_string

module StateMap = Map.Make (struct
  type t = state

  let compare = Stdlib.compare
end)

let update_freq map key =
  StateMap.update key (function None -> Some 1 | Some n -> Some (n + 1)) map

let part2 (input : t) : string =
  input
  |> List.fold_left update_freq StateMap.empty
  |> StateMap.bindings
  |> List.sort (fun (state1, _) (state2, _) ->
      Int.compare (step Red state2) (step Red state1) )
  |> List.fold_left
       (fun (current, total) (next, count) ->
         (next, total + step current next + (6 * (count - 1))) )
       (Red, 0)
  |> snd |> Int.to_string
