open Base
;;

let speclist set_in set_out  =
  let open Stdlib.Arg in
  [ ("-i", Set_string set_in, "input file")
  ; ("-o", Set_string set_out, "output file")
  ]
;;

let () =
  let set_in, set_out = ref "", ref "" in
  Stdlib.Arg.parse (speclist set_in set_out) (Fn.const ()) "transpile -i <input> -o <output>";
  match Numlin.Transpile.files ~in_file:!set_in ~out_file:!set_out with
  | Ok () -> ()
  | Error str -> Stdio.Out_channel.(output_string stderr) str; Stdlib.exit(1);
;;
