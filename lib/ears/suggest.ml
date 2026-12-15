let edit_distance a b =
  let la = String.length a and lb = String.length b in
  let d = Array.make_matrix (la + 1) (lb + 1) 0 in
  for i = 0 to la do
    d.(i).(0) <- i
  done;
  for j = 0 to lb do
    d.(0).(j) <- j
  done;
  for i = 1 to la do
    for j = 1 to lb do
      let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i - 1).(j) + 1) (d.(i).(j - 1) + 1)) (d.(i - 1).(j - 1) + cost)
    done
  done;
  d.(la).(lb)

let suggest name candidates =
  let limit = max 1 (String.length name / 3) in
  let scored =
    List.filter_map
      (fun c ->
        let d = edit_distance (String.lowercase_ascii name) (String.lowercase_ascii c) in
        if d <= limit then Some (d, c) else None)
      candidates
  in
  match List.sort compare scored with
  | (_, c) :: _ -> Printf.sprintf " (did you mean %s?)" c
  | [] -> ""
