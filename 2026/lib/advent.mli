(** Helper functions like combinators that should be opened *)
module Helpers = Helpers

(** Whether example or puzzle input should be read *)
module Input : sig
  type t =
    | Example
    | Input

  val to_string : t -> string
end

(** Example or puzzle input returned as a [string list] of lines  *)
val read_lines_day : d:int -> Input.t -> string list

(** Example or puzzle input returned as a whole [string]  *)
val read_file_day : d:int -> Input.t -> string

(** Print the result of part 1 *)
val print_part1 : string -> unit

(** Print the result of part 2 *)
val print_part2 : string -> unit
