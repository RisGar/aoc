open Core
open Advent.Helpers

let input = List.map ~f:int_of_string @@ Advent.read_lines_day ~d:1 @@ Input

let get_top3 comparator =
  List.fold ~f:( * ) ~init:1
  << List.map ~f:List.hd_exn
  << Fn.flip List.take 3
  << List.sort ~compare:(comparator @@ Comparable.lift compare ~f:List.length)
  << List.sort_and_group ~compare

let part1 = get_top3 Comparable.reverse
let part2 = get_top3 Fn.id

let _ =
  Advent.print_part1 @@ string_of_int @@ part1 input;
  Advent.print_part2 @@ string_of_int @@ part2 input
