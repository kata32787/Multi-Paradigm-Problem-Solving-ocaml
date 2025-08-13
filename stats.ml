(* Function to calculate mean *)
let mean lst =
  let sum = List.fold_left ( +. ) 0.0 (List.map float_of_int lst) in
  sum /. float_of_int (List.length lst)

(* Function to calculate median *)
let median lst =
  let sorted = List.sort compare lst in
  let len = List.length sorted in
  if len mod 2 = 1 then
    float_of_int (List.nth sorted (len / 2))
  else
    let mid1 = List.nth sorted (len / 2 - 1) in
    let mid2 = List.nth sorted (len / 2) in
    (float_of_int mid1 +. float_of_int mid2) /. 2.0

(* Function to calculate mode *)
let mode lst =
  let freq_map =
    List.fold_left
      (fun acc x ->
         let count = try List.assoc x acc + 1 with Not_found -> 1 in
         (x, count) :: List.remove_assoc x acc)
      [] lst
  in
  let max_freq = List.fold_left (fun acc (_, c) -> max acc c) 0 freq_map in
  List.map fst (List.filter (fun (_, c) -> c = max_freq) freq_map)

(* Main function to run and print results *)
let () =
  let numbers = [10; 27; 20; 33; 40; 40; 40; 75] in
  Printf.printf "Numbers: %s\n"
    (String.concat ", " (List.map string_of_int numbers));
  Printf.printf "Mean: %.2f\n" (mean numbers);
  Printf.printf "Median: %.2f\n" (median numbers);
  Printf.printf "Mode: %s\n"
    (String.concat ", " (List.map string_of_int (mode numbers)));
