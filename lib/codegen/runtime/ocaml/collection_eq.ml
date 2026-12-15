(* Sets and partial maps are unordered *)
let[@warning "-32"] set_eq a b =
  List.length a = List.length b && List.for_all (fun x -> List.mem x b) a

let[@warning "-32"] map_eq a b =
  List.length a = List.length b
  && List.for_all (fun (k, v) -> List.assoc_opt k b = Some v) a
