open Core

module State = struct
  type t =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

  let of_letter = function
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | x -> failwith @@ "invalid input: " ^ String.of_char x

  let next = function
    | Red -> Orange
    | Orange -> Yellow
    | Yellow -> Green
    | Green -> Blue
    | Blue -> Violet
    | Violet -> Red

  let furthest_order = function
    | Red -> 0
    | Orange -> 5
    | Yellow -> 4
    | Green -> 3
    | Blue -> 2
    | Violet -> 1

  let compare a b = Int.compare (furthest_order a) (furthest_order b)
end

let input =
  List.map ~f:State.of_letter
  @@ String.to_list
  @@ String.chop_suffix_if_exists ~suffix:"\n"
  @@ Advent.read_file_day ~d:2
  @@ Input

let next_waypoint current steps command =
  current := State.next !current;
  steps := !steps + 1;
  while Poly.(!current <> command) do
    current := State.next !current;
    steps := !steps + 1
  done

let traverse input =
  let current = ref State.Red in
  let steps = ref 0 in
  List.iter ~f:(next_waypoint current steps) input;
  !steps

let part1 input = traverse @@ input
let part2 input = traverse @@ List.sort ~compare:State.compare input

let _ =
  Advent.print_part1 @@ string_of_int @@ part1 input;
  Advent.print_part2 @@ string_of_int @@ part2 input
