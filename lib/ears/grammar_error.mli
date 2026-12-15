(* A malformed construct the grammar recognises itself, so that the
   message can say what is wrong instead of "syntax error at ...". Raised
   from parser actions; [Parse] turns it into a located error. *)
exception Error of { pos : Lexing.position; message : string }
