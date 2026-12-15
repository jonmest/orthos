let nested s = String.concat ("\n" ^ String.make 9 ' ') (String.split_on_char '\n' s)
let row extra fmt = Printf.ksprintf (fun s -> extra ^ s) fmt
let block lines = String.concat "\n" lines
