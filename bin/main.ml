open Parsing.Interface

let parse_input_file () =
  let file = Sys.argv.(1) in
  parse_file file

let () = parse_input_file ()
