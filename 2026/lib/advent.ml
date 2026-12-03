module Helpers = Helpers

module Input = struct
  type t =
    | Example
    | Input

  let to_string e =
    match e with
    | Example -> "example"
    | Input -> "input"
end

let format_int_two_digits n = Printf.sprintf "%02d" n

let read_lines_day ~d:day input =
  In_channel.with_open_text
    ("inputs/" ^ format_int_two_digits day ^ "-" ^ Input.to_string input ^ ".txt")
    In_channel.input_lines

let read_file_day ~d:day input =
  In_channel.with_open_text
    ("inputs/" ^ format_int_two_digits day ^ "-" ^ Input.to_string input ^ ".txt")
    In_channel.input_all

let print_part1 str = print_endline @@ "Part 1: " ^ str
let print_part2 str = print_endline @@ "Part 2: " ^ str
