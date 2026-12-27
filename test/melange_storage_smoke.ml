module PSet = Persistent_sorted_set

let failf fmt = Printf.ksprintf failwith fmt

let require_equal_list label actual expected =
  if actual <> expected then
    failf "%s: expected %s, got %s" label
      (String.concat "," (List.map string_of_int expected))
      (String.concat "," (List.map string_of_int actual))

let () =
  let memory = Hashtbl.create 8 in
  let next_id = ref 0 in
  let reads = ref 0 in
  let storage =
    {
      PSet.store_node =
        (fun ?address:given_address node ->
          incr next_id;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !next_id in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun _address -> ());
    }
  in
  let settings = { PSet.default_settings with branching_factor = 4 } in
  let initial = PSet.of_list_by ~settings ~storage [ 1; 2; 3; 4; 5 ] in
  let address, _ = PSet.store initial in
  let stored = Option.get (PSet.restore ~settings ~count:5 storage address) in
  let root, _ = PSet.store (PSet.remove 5 stored) in
  (match Hashtbl.find memory root with
  | PSet.Leaf _ -> ()
  | PSet.Branch _ -> failwith "expected the remaining leaf to become the root");
  let reopened = Option.get (PSet.restore ~settings ~count:4 storage root) in
  require_equal_list "remove after root collapse"
    (PSet.to_list (PSet.remove 4 reopened))
    [ 1; 2; 3 ];
  reads := 0;
  let set = PSet.of_list_by ~storage [ 3; 1; 2 ] in
  let root, _stored = PSet.store set in
  match PSet.restore ~count:3 storage root with
  | None -> failwith "expected stored set to restore"
  | Some restored ->
      if PSet.count restored <> 3 || PSet.count restored <> 3 then
        failwith "restored Melange count differs";
      if !reads <> 0 then failwith "known Melange count loaded nodes";
      require_equal_list "restored Melange stored set" (PSet.to_list restored)
        [ 1; 2; 3 ]
