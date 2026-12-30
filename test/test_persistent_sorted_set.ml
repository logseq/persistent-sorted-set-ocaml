open Persistent_sorted_set
module Pss = Persistent_sorted_set

let failf fmt = Printf.ksprintf failwith fmt

let validate_set set =
  Pss.validate_invariants set;
  set

let empty () = Pss.empty () |> validate_set

let empty_by ?settings ?storage ?cmp () =
  Pss.empty_by ?settings ?storage ?cmp () |> validate_set

let of_list values = Pss.of_list values |> validate_set

let of_list_by ?settings ?storage ?cmp values =
  Pss.of_list_by ?settings ?storage ?cmp values |> validate_set

let of_sorted_array values = Pss.of_sorted_array values |> validate_set

let of_sorted_array_by ?settings ?storage ?cmp values =
  Pss.of_sorted_array_by ?settings ?storage ?cmp values |> validate_set

let add value set = Pss.add value set |> validate_set
let remove value set = Pss.remove value set |> validate_set

let store set =
  Pss.validate_invariants set;
  let address, stored = Pss.store set in
  (address, validate_set stored)

let restore ?cmp ?settings storage address =
  match Pss.restore ?cmp ?settings storage address with
  | None -> None
  | Some set -> Some (validate_set set)

let assert_equal_list label expected actual =
  if expected <> actual then failf "%s: unexpected list" label

let assert_equal_string_list label expected actual =
  if expected <> actual then
    failf "%s: expected [%s], got [%s]" label
      (String.concat "; " expected)
      (String.concat "; " actual)

let assert_equal_string label expected actual =
  if expected <> actual then
    failf "%s: expected\n%s\ngot\n%s" label expected actual

let assert_equal_int label expected actual =
  if expected <> actual then
    failf "%s: expected %d, got %d" label expected actual

let copy_stored_node = function
  | Leaf values -> Leaf (Array.copy values)
  | Branch (keys, child_addresses) ->
      Branch (Array.copy keys, Array.copy child_addresses)

let force_full_collection () =
  for _ = 1 to 5 do
    Gc.full_major ();
    Gc.compact ()
  done

let stored_addresses memory root =
  let rec loop address =
    match Hashtbl.find_opt memory address with
    | Some (Leaf _) -> [ address ]
    | Some (Branch (_, child_addresses)) ->
        address :: List.concat_map loop (Array.to_list child_addresses)
    | None -> failf "stored address not found: %s" address
  in
  loop root

let assert_raises_invalid_arg label f =
  match f () with
  | exception Invalid_argument _ -> ()
  | exception exn ->
      failf "%s: expected Invalid_argument, got %s" label
        (Printexc.to_string exn)
  | _ -> failf "%s: expected Invalid_argument" label

let irange from_ to_ =
  let rec loop acc current =
    if from_ <= to_ then
      if current < from_ then acc else loop (current :: acc) (current - 1)
    else if current > from_ then acc
    else loop (current :: acc) (current + 1)
  in
  loop [] to_

let shuffled values =
  values
  |> List.mapi (fun index value -> (index * 37 mod 97, value))
  |> List.sort compare |> List.map snd

let shuffled_array size =
  let values = Array.init size Fun.id in
  let seed = ref 0x5eed in
  for i = size - 1 downto 1 do
    seed := ((!seed * 1_103_515_245) + 12_345) land 0x3fffffff;
    let j = !seed mod (i + 1) in
    let value = values.(i) in
    values.(i) <- values.(j);
    values.(j) <- value
  done;
  values

let random_values seed length bound =
  let state = Random.State.make [| seed |] in
  List.init length (fun _ -> Random.State.int state bound)

let best_time samples f =
  let rec loop best remaining =
    if remaining = 0 then best
    else (
      Gc.compact ();
      let start = Sys.time () in
      let result = f () in
      let elapsed = Sys.time () -. start in
      ignore (Sys.opaque_identity result);
      let best =
        match best with
        | None -> Some elapsed
        | Some best -> Some (min best elapsed)
      in
      loop best (remaining - 1))
  in
  match loop None samples with
  | Some elapsed -> elapsed
  | None -> invalid_arg "best_time requires at least one sample"

let sorted_unique values = List.sort_uniq compare values

let remove_values values removals =
  let removals = sorted_unique removals in
  List.filter (fun value -> not (List.mem value removals)) values

let take n values =
  let rec loop acc n = function
    | _ when n <= 0 -> List.rev acc
    | [] -> List.rev acc
    | value :: rest -> loop (value :: acc) (n - 1) rest
  in
  loop [] n values

let roundtrip_set set =
  let memory = Hashtbl.create 64 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (to_list set)) in
  match restore ~cmp:compare storage root with
  | Some restored -> restored
  | None -> failwith "roundtrip_set should restore the stored root"

let root_node_exn label set =
  match root_node set with
  | Some root -> root
  | None -> failf "%s: expected an in-memory root node" label

let compare_pair_with_nil_wildcard (x0, x1) (y0, y1) =
  let compare_part left right =
    match (left, right) with
    | Some left, Some right -> compare left right
    | _ -> 0
  in
  match compare_part x0 y0 with
  | 0 -> compare_part x1 y1
  | n when n < 0 -> -1
  | _ -> 1

let quotient_compare divisor left right =
  compare (left / divisor) (right / divisor)

let bucket_representatives divisor values =
  let seen = Hashtbl.create 16 in
  values
  |> List.filter (fun value ->
      let bucket = value / divisor in
      if Hashtbl.mem seen bucket then false
      else (
        Hashtbl.add seen bucket ();
        true))
  |> List.sort (quotient_compare divisor)

let bucket_range divisor ~from_ ~to_ values =
  List.filter
    (fun value ->
      let bucket = value / divisor in
      bucket >= from_ / divisor && bucket <= to_ / divisor)
    values

let test_show_node_tree_string () =
  let one_leaf =
    root_node_exn "one-leaf show_node"
      (of_list_by
         ~settings:{ default_settings with branching_factor = 3 }
         ~cmp:compare [ 3; 1; 2 ])
  in
  assert_equal_string "show_node renders leaf values"
    "Leaf(address=none len=3 values=[1; 2; 3])"
    (show_node string_of_int one_leaf);
  let branch_root =
    root_node_exn "branch show_node"
      (of_list_by
         ~settings:{ default_settings with branching_factor = 3 }
         ~cmp:compare [ 7; 6; 5; 4; 3; 2; 1; 0 ])
  in
  assert_equal_string "show_node renders branch children"
    "Branch(address=none keys=[2; 5; 7])\n\
    \  Leaf(address=none len=3 values=[0; 1; 2])\n\
    \  Leaf(address=none len=3 values=[3; 4; 5])\n\
    \  Leaf(address=none len=2 values=[6; 7])"
    (show_node string_of_int branch_root);
  (match root_node (empty ()) with
  | None -> ()
  | Some _ -> failwith "empty set should not expose a root node");
  let memory = Hashtbl.create 8 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let _, stored =
    store
      (of_list_by ~storage
         ~settings:{ default_settings with branching_factor = 4 }
         ~cmp:compare (irange 0 9))
  in
  (match root_node stored with
  | None -> ()
  | Some _ -> failwith "deferred stored set should not expose a root node");
  let edited_root = root_node_exn "edited stored show_node" (add 10 stored) in
  assert_equal_string
    "show_node renders storage refs without materializing them"
    "Branch(address=node-4 keys=[3; 7; 10])\n\
    \  Ref(address=node-1 max_key=3)\n\
    \  Ref(address=node-2 max_key=7)\n\
    \  Leaf(address=node-3 len=3 values=[8; 9; 10])"
    (show_node string_of_int edited_root)

let test_store_preserves_memory_tree_shape () =
  let memory = Hashtbl.create 8 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { default_settings with branching_factor = 4 } in
  let set =
    List.fold_left
      (fun set value -> add value set)
      (empty_by ~storage ~settings ~cmp:compare ())
      (irange 0 8)
  in
  let root, stored = store set in
  assert_equal_int "storing a memory tree writes its leaves and root" 5 !writes;
  assert_equal_list "stored memory tree keeps sorted values" (irange 0 8)
    (to_list stored);
  match Hashtbl.find_opt memory root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "store preserves memory tree branch keys" [ 1; 3; 5; 8 ]
        (Array.to_list keys);
      assert_equal_string_list "store preserves memory tree child addresses"
        [ "node-1"; "node-2"; "node-3"; "node-4" ]
        (Array.to_list child_addresses);
      let child_values =
        List.map
          (fun address ->
            match Hashtbl.find_opt memory address with
            | Some (Leaf values) -> Array.to_list values
            | Some (Branch _) ->
                failwith "memory tree children should be leaves"
            | None -> failwith "memory tree child address should exist")
          (Array.to_list child_addresses)
      in
      assert_equal_list "store preserves memory tree leaf boundaries"
        [ [ 0; 1 ]; [ 2; 3 ]; [ 4; 5 ]; [ 6; 7; 8 ] ]
        child_values
  | Some (Leaf _) -> failwith "stored memory tree should keep a branch root"
  | None -> failwith "stored memory tree root should exist"

let test_restored_add_uses_balanced_leaf_split () =
  let memory = Hashtbl.create 8 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { default_settings with branching_factor = 4 } in
  let root, _ =
    store (of_list_by ~storage ~settings ~cmp:compare (irange 0 7))
  in
  let restored =
    match restore ~cmp:compare ~settings storage root with
    | Some restored -> restored
    | None -> failwith "restore should find balanced split setup"
  in
  let added_root, _ = store (add 8 restored) in
  assert_equal_int "balanced restored add writes two split leaves and root" 6
    !writes;
  match Hashtbl.find_opt memory added_root with
  | Some (Branch (keys, child_addresses)) -> (
      assert_equal_list "balanced restored add updates branch keys" [ 3; 5; 8 ]
        (Array.to_list keys);
      assert_equal_string_list
        "balanced restored add reuses unchanged left leaf"
        [ "node-1"; "node-2"; "node-5" ]
        (Array.to_list child_addresses);
      match
        (Hashtbl.find_opt memory "node-2", Hashtbl.find_opt memory "node-5")
      with
      | Some (Leaf left), Some (Leaf right) ->
          assert_equal_list "balanced restored add left split leaf" [ 4; 5 ]
            (Array.to_list left);
          assert_equal_list "balanced restored add right split leaf" [ 6; 7; 8 ]
            (Array.to_list right)
      | _ -> failwith "balanced restored add should write split leaves")
  | Some (Leaf _) -> failwith "balanced restored add root should be a branch"
  | None -> failwith "balanced restored add root should exist"

let test_storage_backed_pure_trees_do_not_rescan_before_edits () =
  let build_storage () =
    let memory = Hashtbl.create 16 in
    {
      store_node =
        (fun ?address:given_address node ->
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int (Hashtbl.length memory) in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let values = irange 0 19_999 in
  let storage = build_storage () in
  let plain_add_time = best_time 3 (fun () -> of_list_by ~cmp:compare values) in
  let storage_add_time =
    best_time 3 (fun () -> of_list_by ~storage ~cmp:compare values)
  in
  if storage_add_time > plain_add_time *. 4. then
    failf
      "storage-backed pure add should avoid full-tree scans: plain %.4fs, \
       storage %.4fs"
      plain_add_time storage_add_time;
  let values_array = Array.init 20_000 Fun.id in
  let removals = List.init 10_000 (fun index -> index * 2) in
  let plain = of_sorted_array_by ~cmp:compare values_array in
  let storage_backed =
    of_sorted_array_by ~storage:(build_storage ()) ~cmp:compare values_array
  in
  let plain_remove_time =
    best_time 3 (fun () ->
        List.fold_left (fun set value -> remove value set) plain removals)
  in
  let storage_remove_time =
    best_time 3 (fun () ->
        List.fold_left
          (fun set value -> remove value set)
          storage_backed removals)
  in
  if storage_remove_time > plain_remove_time *. 4. then
    failf
      "storage-backed pure remove should avoid full-tree scans: plain %.4fs, \
       storage %.4fs"
      plain_remove_time storage_remove_time

let test_of_list_by_bulk_builds_without_chained_updates () =
  let values = shuffled_array 50_000 in
  let values_list = Array.to_list values in
  let bulk_baseline_time =
    best_time 3 (fun () ->
        let sorted_values = Array.copy values in
        Array.sort compare sorted_values;
        of_sorted_array_by ~cmp:compare sorted_values)
  in
  let of_list_time =
    best_time 3 (fun () -> of_list_by ~cmp:compare values_list)
  in
  if of_list_time > bulk_baseline_time *. 1.6 then
    failf
      "of_list_by should bulk-build after sorting instead of chaining updates: \
       baseline %.4fs, of_list_by %.4fs"
      bulk_baseline_time of_list_time;
  let grouped =
    of_list_by ~cmp:(quotient_compare 10) [ 21; 5; 14; 29; 3; 17; 11 ]
  in
  assert_equal_list
    "of_list_by preserves first representatives for comparator-equal values"
    [ 5; 14; 21 ] (to_list grouped)

let test_to_list_materializes_tree_linearly () =
  let set =
    of_sorted_array_by
      ~settings:{ default_settings with branching_factor = 2 }
      ~cmp:compare (Array.init 50_000 Fun.id)
  in
  let fold_time =
    best_time 3 (fun () -> fold (fun acc value -> value :: acc) [] set)
  in
  let to_list_time = best_time 3 (fun () -> to_list set) in
  if to_list_time > fold_time *. 2.5 then
    failf
      "to_list should materialize without repeated list copying: fold %.4fs, \
       to_list %.4fs"
      fold_time to_list_time

let test_settings_control_storage_branching_factor () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let custom_settings = { default_settings with branching_factor = 4 } in
  let set =
    of_list_by ~storage ~settings:custom_settings ~cmp:compare (irange 0 9)
  in
  if settings set <> custom_settings then
    failwith "settings should expose custom branching factor";
  let root, _ = store set in
  assert_equal_int "custom branching factor controls leaf count" 4 !writes;
  assert_equal_string_list
    "stored_addresses reports root and custom-sized leaves"
    [ root; "node-1"; "node-2"; "node-3" ]
    (stored_addresses memory root);
  (match Hashtbl.find_opt memory root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "root branch keys use custom leaf boundaries"
        [ 3; 7; 9 ] (Array.to_list keys);
      assert_equal_list "root branch addresses use custom leaf boundaries"
        [ "node-1"; "node-2"; "node-3" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "custom branching factor should create a branch root"
  | None -> failwith "custom root should be stored");
  if settings (empty ()) <> default_settings then
    failwith "empty should use default settings";
  if default_settings.ref_type <> Weak then
    failwith "default settings should use weak refs";
  let default_root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 9)) in
  match Hashtbl.find_opt memory default_root with
  | Some (Leaf values) ->
      assert_equal_list "default branching factor keeps small sets in one leaf"
        (irange 0 9) (Array.to_list values)
  | Some _ ->
      failwith "default branching factor should keep ten values in one leaf"
  | None -> failwith "default root should be stored"

let test_restore_preserves_settings_for_later_edits () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let custom_settings = { default_settings with branching_factor = 4 } in
  let root, _ =
    store
      (of_list_by ~storage ~settings:custom_settings ~cmp:compare (irange 0 15))
  in
  assert_equal_int "custom restore setup writes four leaves plus root" 5 !writes;
  reads := 0;
  accessed := [];
  let restored =
    match restore ~cmp:compare ~settings:custom_settings storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the custom stored root"
  in
  if settings restored <> custom_settings then
    failwith "restore should remember supplied settings";
  let added = add 16 restored in
  assert_equal_int "custom restored add reads only root and target leaf" 2
    !reads;
  assert_equal_string_list
    "custom restored add accesses only root and target leaf" [ "node-4"; root ]
    !accessed;
  let added_root, _ = store added in
  if added_root = root then
    failwith "custom restored add should create a new root";
  assert_equal_int
    "custom restored add splits leaves and branch levels by restored branching \
     factor"
    10 !writes;
  assert_equal_string_list
    "custom restored add reuses unchanged leaves and stores split branch levels"
    [
      added_root;
      "node-5";
      "node-1";
      "node-2";
      "node-9";
      "node-3";
      "node-4";
      "node-8";
    ]
    (stored_addresses memory added_root);
  match Hashtbl.find_opt memory added_root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "custom restored add root keys follow branching factor"
        [ 7; 16 ] (Array.to_list keys);
      assert_equal_list
        "custom restored add root addresses point at split branch nodes"
        [ "node-5"; "node-9" ] (Array.to_list child_addresses)
  | Some _ -> failwith "custom restored add root should be a branch"
  | None -> failwith "custom restored add root should be stored"

let test_ref_type_controls_restored_node_cache () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address (Marshal.to_string node []);
          address);
      restore_node =
        (fun address ->
          incr reads;
          Option.map
            (fun bytes -> Marshal.from_string bytes 0)
            (Hashtbl.find_opt memory address));
      accessed = (fun _ -> ());
    }
  in
  let strong_settings = { branching_factor = 4; ref_type = Strong } in
  let weak_settings = { branching_factor = 4; ref_type = Weak } in
  let root, _ =
    store
      (of_list_by ~storage ~settings:strong_settings ~cmp:compare (irange 0 15))
  in
  reads := 0;
  let strong =
    match restore ~cmp:compare ~settings:strong_settings storage root with
    | Some restored -> restored
    | None -> failwith "strong restore should find the stored root"
  in
  if not (mem 15 strong) then
    failwith "strong restored set should contain stored value";
  let strong_first_reads = !reads in
  if not (mem 15 strong) then
    failwith "strong restored set should contain stored value again";
  assert_equal_int "strong ref-type should keep restored nodes cached"
    strong_first_reads !reads;
  reads := 0;
  let weak =
    match restore ~cmp:compare ~settings:weak_settings storage root with
    | Some restored -> restored
    | None -> failwith "weak restore should find the stored root"
  in
  if not (mem 15 weak) then
    failwith "weak restored set should contain stored value";
  let weak_first_reads = !reads in
  if not (mem 15 weak) then
    failwith "weak restored set should contain stored value again";
  assert_equal_int "weak ref-type should reuse restored nodes before collection"
    weak_first_reads !reads;
  Gc.full_major ();
  Gc.compact ();
  if not (mem 15 weak) then
    failwith "weak restored set should contain stored value after collection";
  if !reads <= weak_first_reads then
    failwith
      "weak ref-type should allow restored nodes to be released and fetched \
       again"

let test_strong_cache_eviction_reloads_nodes () =
  (* enough nodes to exceed the bounded strong cache: branching 4 over 5000
     items makes ~1250 leaves plus branches, well past the 1024 cap *)
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { branching_factor = 4; ref_type = Strong } in
  let root, _ =
    store
      (of_list_by ~storage ~settings ~cmp:compare (irange 0 4999))
  in
  let strong =
    match restore ~cmp:compare ~settings storage root with
    | Some restored -> restored
    | None -> failwith "strong restore should find the stored root"
  in
  let count_all = List.length (to_list strong) in
  assert_equal_int "all items visible after eviction-prone scan" 5000 count_all;
  if not (mem 0 strong && mem 4999 strong && mem 2500 strong) then
    failwith "evicted and reloaded nodes should still answer membership";
  (* scanning the whole set touches more nodes than the cache holds, so
     reloading through storage must have happened *)
  let reads_after_first_pass = !reads in
  let count_again = List.length (to_list strong) in
  assert_equal_int "second pass keeps all items visible" 5000 count_again;
  if !reads <= reads_after_first_pass then
    failwith "evicted nodes should be reloaded from storage on later access"

let test_weak_cache_eviction_reloads_nodes () =
  (* Keep restored node copies alive externally. Then weak slots cannot be
     collected, so any reload on the second full scan must come from bounded
     cache eviction rather than ordinary weak-reference collection. *)
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let restored_nodes = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          match Hashtbl.find_opt memory address with
          | None -> None
          | Some stored ->
              let node = copy_stored_node stored in
              restored_nodes := node :: !restored_nodes;
              Some node);
      accessed = (fun _ -> ());
    }
  in
  let settings = { branching_factor = 4; ref_type = Weak } in
  let root, _ =
    store
      (of_list_by ~storage ~settings ~cmp:compare (irange 0 4999))
  in
  let weak =
    match restore ~cmp:compare ~settings storage root with
    | Some restored -> restored
    | None -> failwith "weak restore should find the stored root"
  in
  let count_all = List.length (to_list weak) in
  assert_equal_int "all items visible after eviction-prone weak scan" 5000 count_all;
  let reads_after_first_pass = !reads in
  let count_again = List.length (to_list weak) in
  assert_equal_int "second weak scan keeps all items visible" 5000 count_again;
  if !restored_nodes = [] then
    failwith "weak test should retain restored nodes externally";
  if !reads <= reads_after_first_pass then
    failwith "evicted weak-cache nodes should be reloaded from storage on later access"

let test_reclaimable_ref_types_release_restored_nodes_after_gc () =
  let check ref_type label =
    let memory = Hashtbl.create 16 in
    let writes = ref 0 in
    let restored_slots = ref [] in
    let storage =
      {
        store_node =
          (fun ?address:given_address node ->
            incr writes;
            let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
            Hashtbl.replace memory address node;
            address);
        restore_node =
          (fun address ->
            match Hashtbl.find_opt memory address with
            | None -> None
            | Some stored ->
                let node = copy_stored_node stored in
                let slot = Weak.create 1 in
                Weak.set slot 0 (Some node);
                restored_slots := slot :: !restored_slots;
                Some node);
        accessed = (fun _ -> ());
      }
    in
    let settings = { branching_factor = 4; ref_type } in
    let root, _ =
      store (of_list_by ~storage ~settings ~cmp:compare (irange 0 15))
    in
    let restored =
      match restore ~cmp:compare ~settings storage root with
      | Some restored -> restored
      | None -> failf "%s restore should find the stored root" label
    in
    if not (mem 15 restored) then
      failf "%s restored set should contain stored value" label;
    if !restored_slots = [] then
      failf "%s test should observe restored nodes" label;
    force_full_collection ();
    if List.exists (fun slot -> Weak.check slot 0) !restored_slots then
      failf "%s ref-type should release restored nodes after GC" label
  in
  check Weak "weak"

let test_settings_validate_branching_factor () =
  let settings = { default_settings with branching_factor = max_int } in
  let check set =
    assert_equal_int "maximum branching factor count" 2 (count set);
    assert_equal_list "maximum branching factor values" [ 1; 2 ] (to_list set)
  in
  check (of_list_by ~settings [ 2; 1 ]);
  check (of_sorted_array_by ~settings [| 1; 2 |]);
  check (add_sorted_array [| 1; 2 |] (empty_by ~settings ()));
  assert_raises_invalid_arg "empty_by rejects branching factors below two"
    (fun () ->
      ignore
        (empty_by
           ~settings:{ default_settings with branching_factor = 1 }
           ~cmp:compare ()));
  assert_raises_invalid_arg "of_list_by rejects non-positive branching factors"
    (fun () ->
      ignore
        (of_list_by
           ~settings:{ default_settings with branching_factor = 0 }
           ~cmp:compare [ 1; 2; 3 ]));
  let memory = Hashtbl.create 1 in
  let storage =
    {
      store_node =
        (fun ?address:_given_address node ->
          Hashtbl.replace memory "root" node;
          "root");
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  assert_raises_invalid_arg "restore rejects invalid branching factors"
    (fun () ->
      ignore
        (restore ~cmp:compare
           ~settings:{ default_settings with branching_factor = 1 }
           storage "root"))

let test_of_sorted_array_uses_sorted_input_and_settings () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let custom_settings = { default_settings with branching_factor = 3 } in
  let set =
    of_sorted_array_by ~storage ~settings:custom_settings ~cmp:compare
      [| 0; 1; 1; 2; 3; 3; 4; 5; 6 |]
  in
  assert_equal_list "of_sorted_array_by drops adjacent comparator-equal values"
    (irange 0 6) (to_list set);
  if settings set <> custom_settings then
    failwith "of_sorted_array_by should preserve settings";
  let root, _ = store set in
  assert_equal_int "of_sorted_array_by settings control stored leaf count" 4
    !writes;
  assert_equal_string_list "of_sorted_array_by stores with custom-sized leaves"
    [ root; "node-1"; "node-2"; "node-3" ]
    (stored_addresses memory root);
  (match Hashtbl.find_opt memory root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "of_sorted_array_by branch keys follow custom chunks"
        [ 2; 5; 6 ] (Array.to_list keys);
      assert_equal_list
        "of_sorted_array_by branch addresses follow custom chunks"
        [ "node-1"; "node-2"; "node-3" ]
        (Array.to_list child_addresses)
  | Some _ ->
      failwith "of_sorted_array_by custom settings should create a branch root"
  | None -> failwith "of_sorted_array_by root should be stored");
  let descending =
    of_sorted_array_by
      ~cmp:(fun left right -> compare right left)
      [| 9; 7; 7; 5 |]
  in
  assert_equal_list "of_sorted_array_by respects custom comparator order"
    [ 9; 7; 5 ] (to_list descending);
  assert_equal_list "of_sorted_array uses default comparator" [ 1; 2; 3 ]
    (to_list (of_sorted_array [| 1; 2; 2; 3 |]))

let test_sorted_order_and_uniqueness () =
  let set = of_list (List.rev (irange 10 20)) in
  assert_equal_list "set iterates in sorted order" (irange 10 20) (to_list set);
  let with_duplicates = of_list [ 3; 2; 1; 2; 3; 4 ] in
  assert_equal_list "set removes duplicate comparator-equal values"
    [ 1; 2; 3; 4 ] (to_list with_duplicates);
  assert_equal_int "count reports unique values" 4 (count with_duplicates);
  if not (mem 3 with_duplicates) then failwith "mem should find present values";
  if mem 5 with_duplicates then failwith "mem should reject absent values";
  assert_equal_list "remove deletes present values" [ 1; 2; 4 ]
    (to_list (remove 3 with_duplicates))

let test_custom_comparator_and_uniqueness () =
  let descending =
    of_list_by ~cmp:(fun left right -> compare right left) [ 1; 2; 3 ]
  in
  assert_equal_list "custom comparator controls order" [ 3; 2; 1 ]
    (to_list descending);
  let values = shuffled (irange 0 120) in
  let representatives = bucket_representatives 10 values in
  let grouped =
    List.fold_left
      (fun set value -> add value set)
      (empty_by ~cmp:(quotient_compare 10) ())
      values
  in
  assert_equal_list "custom comparator keeps one value per comparator bucket"
    representatives (to_list grouped);
  assert_equal_list "slice returns the representative for one comparator bucket"
    (bucket_range 10 ~from_:30 ~to_:30 representatives)
    (slice ~from_:30 ~to_:30 grouped)

let test_equal_comparator_slice_ranges () =
  let values10 = shuffled (irange 0 5000) in
  let representatives10 = bucket_representatives 10 values10 in
  let set10 =
    List.fold_left
      (fun set value -> add value set)
      (empty_by ~cmp:(quotient_compare 10) ())
      values10
  in
  assert_equal_list
    "slice returns the representative comparator-equal to a single bound"
    (bucket_range 10 ~from_:30 ~to_:30 representatives10)
    (slice ~from_:30 ~to_:30 set10);
  assert_equal_list "slice returns representatives across a grouped range"
    (bucket_range 10 ~from_:130 ~to_:4970 representatives10)
    (slice ~from_:130 ~to_:4970 set10);
  assert_equal_list
    "reverse slice returns the representative comparator-equal to a single \
     bound"
    (List.rev (bucket_range 10 ~from_:30 ~to_:30 representatives10))
    (rslice ~from_:30 ~to_:30 set10);
  assert_equal_list
    "reverse slice returns representatives across a grouped range"
    (List.rev (bucket_range 10 ~from_:130 ~to_:4970 representatives10))
    (rslice ~from_:4970 ~to_:130 set10);
  let values100 = shuffled (irange 0 5000) in
  let representatives100 = bucket_representatives 100 values100 in
  let set100 =
    List.fold_left
      (fun set value -> add value set)
      (empty_by ~cmp:(quotient_compare 100) ())
      values100
  in
  assert_equal_list
    "coarse slice returns the lower comparator bucket representative"
    (bucket_range 100 ~from_:30 ~to_:30 representatives100)
    (slice ~from_:30 ~to_:30 set100);
  assert_equal_list
    "coarse slice returns representatives across a grouped range"
    (bucket_range 100 ~from_:130 ~to_:4850 representatives100)
    (slice ~from_:130 ~to_:4850 set100);
  assert_equal_list
    "coarse reverse slice returns the lower comparator bucket representative"
    (List.rev (bucket_range 100 ~from_:30 ~to_:30 representatives100))
    (rslice ~from_:30 ~to_:30 set100);
  assert_equal_list
    "coarse reverse slice returns representatives across a grouped range"
    (List.rev (bucket_range 100 ~from_:130 ~to_:4850 representatives100))
    (rslice ~from_:4850 ~to_:130 set100)

let test_restored_equal_comparator_slice_ranges () =
  let memory = Hashtbl.create 256 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let values = shuffled (irange 0 5000) in
  let representatives = bucket_representatives 10 values in
  let original =
    List.fold_left
      (fun set value -> add value set)
      (empty_by ~storage ~cmp:(quotient_compare 10) ())
      values
  in
  let root, _ = store original in
  let restored =
    match restore ~cmp:(quotient_compare 10) storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored grouped set"
  in
  assert_equal_list
    "restored slice returns representatives across a grouped range"
    (bucket_range 10 ~from_:130 ~to_:4970 representatives)
    (slice ~from_:130 ~to_:4970 restored);
  assert_equal_list
    "restored reverse slice returns representatives across a grouped range"
    (List.rev (bucket_range 10 ~from_:130 ~to_:4970 representatives))
    (rslice ~from_:4970 ~to_:130 restored)

let test_pair_comparator_nil_wildcard_slices () =
  let set =
    empty_by ~cmp:compare_pair_with_nil_wildcard ()
    |> add (Some "a", Some "b")
    |> add (Some "b", Some "x")
    |> add (Some "b", Some "q")
    |> add (Some "a", Some "d")
  in
  assert_equal_list "wildcard slice matches all values"
    [
      (Some "a", Some "b");
      (Some "a", Some "d");
      (Some "b", Some "q");
      (Some "b", Some "x");
    ]
    (slice ~from_:(None, None) ~to_:(None, None) set);
  assert_equal_list "wildcard slice matches first component"
    [ (Some "a", Some "b"); (Some "a", Some "d") ]
    (slice ~from_:(Some "a", None) ~to_:(Some "a", None) set);
  assert_equal_list "wildcard slice matches exact tuple"
    [ (Some "b", Some "q") ]
    (slice ~from_:(Some "b", Some "q") ~to_:(Some "b", Some "q") set);
  assert_equal_list "wildcard slice handles non-matching subrange"
    [ (Some "a", Some "d"); (Some "b", Some "q") ]
    (slice ~from_:(Some "a", Some "c") ~to_:(Some "b", Some "r") set);
  assert_equal_list
    "wildcard slice includes later values for an open non-matching upper tuple"
    [ (Some "b", Some "x") ]
    (slice ~from_:(Some "b", Some "r") ~to_:(Some "c", None) set);
  assert_equal_list
    "wildcard slice returns empty values for an out-of-range tuple bucket" []
    (slice ~from_:(Some "c", None) ~to_:(Some "c", None) set)

let test_upstream_fractional_slice_boundaries () =
  let float_range from_ to_ = irange from_ to_ |> List.map float_of_int in
  let assert_float_slice label ?from_ ?to_ expected set =
    assert_equal_list label expected (slice ?from_ ?to_ set)
  in
  let assert_float_rslice label ?from_ ?to_ expected set =
    assert_equal_list label expected (rslice ?from_ ?to_ set)
  in
  let large = of_list (float_range 0 5000 |> shuffled) in
  assert_float_slice
    "upstream slice lower bound between keys skips earlier values" ~from_:0.5
    (float_range 1 5000) large;
  assert_float_slice
    "upstream slice upper bound between keys stops before following values"
    ~to_:4999.5 (float_range 0 4999) large;
  assert_float_slice
    "upstream slice fractional middle range includes only matching values"
    ~from_:2499.5 ~to_:2500.5 [ 2500.0 ] large;
  assert_float_slice "upstream slice fractional gap with no members is empty"
    ~from_:2500.1 ~to_:2500.9 [] large;
  assert_float_rslice
    "upstream reverse slice lower bound between keys skips higher values"
    ~from_:4999.5 (float_range 4999 0) large;
  assert_float_rslice
    "upstream reverse slice upper bound between keys stops before lower values"
    ~to_:0.5 (float_range 5000 1) large;
  assert_float_rslice
    "upstream reverse slice fractional middle range includes only matching \
     values"
    ~from_:2500.5 ~to_:2499.5 [ 2500.0 ] large;
  assert_float_rslice
    "upstream reverse slice fractional gap with no members is empty"
    ~from_:2500.9 ~to_:2500.1 [] large;
  let small = of_list (float_range 0 10 |> List.rev) in
  assert_float_slice "upstream one-leaf slice handles fractional lower bounds"
    ~from_:0.5 (float_range 1 10) small;
  assert_float_slice "upstream one-leaf slice handles fractional upper bounds"
    ~to_:9.5 (float_range 0 9) small;
  assert_float_rslice
    "upstream one-leaf reverse slice handles fractional lower bounds" ~from_:9.5
    (float_range 9 0) small;
  assert_float_rslice
    "upstream one-leaf reverse slice handles fractional upper bounds" ~to_:0.5
    (float_range 10 1) small

let test_slice_boundaries () =
  let set = of_list (shuffled (irange 0 5000)) in
  let expect label from_ to_ values =
    assert_equal_list label values (slice ?from_ ?to_ set)
  in
  expect "slice all" None None (irange 0 5000);
  expect "slice lower outside" (Some (-1)) None (irange 0 5000);
  expect "slice lower exact" (Some 1) None (irange 1 5000);
  expect "slice upper exact" None (Some 1) [ 0; 1 ];
  expect "slice inclusive middle" (Some 2499) (Some 2501) [ 2499; 2500; 2501 ];
  expect "slice single exact" (Some 2500) (Some 2500) [ 2500 ];
  expect "slice empty above" (Some 5001) (Some 5002) []

let test_reverse_slice_boundaries () =
  let set = of_list (shuffled (irange 0 5000)) in
  let expect label from_ to_ values =
    assert_equal_list label values (rslice ?from_ ?to_ set)
  in
  expect "rslice all" None None (irange 5000 0);
  expect "rslice upper outside" (Some 5001) None (irange 5000 0);
  expect "rslice lower exact" (Some 1) None [ 1; 0 ];
  expect "rslice to exact" None (Some 4999) [ 5000; 4999 ];
  expect "rslice inclusive middle" (Some 2501) (Some 2499) [ 2501; 2500; 2499 ];
  expect "rslice single exact" (Some 2500) (Some 2500) [ 2500 ];
  expect "rslice empty below" (Some (-1)) (Some (-2)) []

let test_seek () =
  let set = of_list (irange 0 1000) in
  let seq = seq set in
  let rseq = rseq set in
  assert_equal_list "seek on ascending sequence" (irange 500 1000)
    (seq_to_list (seek 500 seq));
  assert_equal_list "seek on descending sequence" (irange 500 0)
    (seq_to_list (seek 500 rseq));
  assert_equal_list "seek can be chained on ascending sequence"
    (irange 750 1000)
    (seq |> seek 250 |> seek 750 |> seq_to_list);
  assert_equal_list "ascending seek results can be reversed" (irange 1000 750)
    (seq |> seek 250 |> seek 750 |> seq_reverse |> seq_to_list);
  assert_equal_list "seek can be chained on descending sequence" (irange 250 0)
    (rseq |> seek 750 |> seek 250 |> seq_to_list);
  assert_equal_list "descending seek results can be reversed" (irange 0 250)
    (rseq |> seek 750 |> seek 250 |> seq_reverse |> seq_to_list)

let test_slice_sequences_are_seekable_and_reversible () =
  let set = of_list (irange 0 10000) in
  assert_equal_list "seek works on ascending slice sequences" (irange 5000 7500)
    (slice_seq ~from_:2500 ~to_:7500 set |> seek 5000 |> seq_to_list);
  assert_equal_list "seek can be chained on ascending slice sequences" [ 7500 ]
    (slice_seq ~from_:2500 ~to_:7500 set
    |> seek 5000 |> seek 7500 |> seq_to_list);
  assert_equal_list "ascending slice sequences can be reversed"
    (irange 7500 5000)
    (slice_seq ~from_:2500 ~to_:7500 set
    |> seek 5000 |> seq_reverse |> seq_to_list);
  assert_equal_list "seek works on reverse slice sequences" (irange 5000 2500)
    (rslice_seq ~from_:7500 ~to_:2500 set |> seek 5000 |> seq_to_list);
  assert_equal_list "seek can be chained on reverse slice sequences" [ 2500 ]
    (rslice_seq ~from_:7500 ~to_:2500 set
    |> seek 5000 |> seek 2500 |> seq_to_list);
  assert_equal_list "reverse slice sequences can be reversed" (irange 2500 5000)
    (rslice_seq ~from_:7500 ~to_:2500 set
    |> seek 5000 |> seq_reverse |> seq_to_list)

let test_fold_reduces_sets_and_sequences () =
  let sum acc value = acc + value in
  let set = of_list (irange 0 5000) in
  assert_equal_int "fold empty set returns init" 0 (fold sum 0 (empty ()));
  assert_equal_int "fold sums full set" 12_502_500 (fold sum 0 set);
  assert_equal_int "fold_seq sums ascending sequence" 12_502_500
    (fold_seq sum 0 (seq set));
  assert_equal_int "fold_seq sums descending sequence" 12_502_500
    (fold_seq sum 0 (rseq set));
  assert_equal_int "fold_list sums slice" 7_502_500
    (fold_list sum 0 (slice ~from_:1000 ~to_:4000 set));
  assert_equal_int "fold_list sums reverse slice" 7_502_500
    (fold_list sum 0 (rslice ~from_:4000 ~to_:1000 set));
  assert_equal_int "fold_seq sums seek result" 12_471_375
    (fold_seq sum 0 (seq set |> seek 250));
  assert_equal_int "fold_seq sums reversed seek result" 12_471_375
    (fold_seq sum 0 (seq set |> seek 250 |> seq_reverse))

let test_core__iter_over_transient () =
  let original = of_list (irange 0 99) in
  let sequence = seq original in
  let ocaml_sequence = to_seq sequence in
  let changed = add 100 original in
  assert_equal_list "persistent sequence keeps the original values after add"
    (irange 0 99) (seq_to_list sequence);
  assert_equal_int "persistent sequence reduces original values" 4_950
    (fold_seq ( + ) 0 sequence);
  assert_equal_int "standard sequence reduces original values" 4_950
    (Seq.fold_left ( + ) 0 ocaml_sequence);
  assert_equal_list "original persistent set is unchanged after add"
    (irange 0 99) (to_list original);
  assert_equal_list "new persistent set contains the added value" (irange 0 100)
    (to_list changed)

let test_upstream_stresstest_btset_parity () =
  for iteration = 0 to 9 do
    let size = 1200 in
    let xs =
      random_values (1000 + iteration) (1 + (iteration * 137 mod size)) size
    in
    let xs_sorted = sorted_unique xs in
    let rm =
      random_values (2000 + iteration) (iteration * 311 mod (size * 3)) size
    in
    let full_rm = shuffled (xs @ rm) in
    let expected_after_remove = remove_values xs_sorted rm in
    let cases =
      [
        ("conj", of_list xs);
        ("bulk", of_list (List.rev xs));
        ("lazy", roundtrip_set (of_list xs));
      ]
    in
    List.iter
      (fun (method_name, set0) ->
        assert_equal_list
          ("stresstest-btset " ^ method_name ^ " builds sorted unique values")
          xs_sorted (to_list set0);
        assert_equal_int
          ("stresstest-btset " ^ method_name ^ " count")
          (List.length xs_sorted) (count set0);
        let set1 = List.fold_left (fun set value -> remove value set) set0 rm in
        assert_equal_list
          ("stresstest-btset " ^ method_name ^ " disj")
          expected_after_remove (to_list set1);
        assert_equal_int
          ("stresstest-btset " ^ method_name ^ " disj count")
          (List.length expected_after_remove)
          (count set1);
        let set2 =
          List.fold_left (fun set value -> remove value set) set0 full_rm
        in
        assert_equal_list
          ("stresstest-btset " ^ method_name ^ " full disj")
          [] (to_list set2))
      cases
  done

let test_upstream_stresstest_slice_parity () =
  for iteration = 0 to 11 do
    let size = 2000 in
    let xs =
      random_values (3000 + iteration) (1 + (iteration * 257 mod size)) size
    in
    let xs_sorted = sorted_unique xs in
    let left =
      1000 - Random.State.int (Random.State.make [| 4000 + iteration |]) 2000
    in
    let right =
      1000 + Random.State.int (Random.State.make [| 5000 + iteration |]) 2000
    in
    let from_ = min left right in
    let to_ = max left right in
    let expected =
      List.filter (fun value -> from_ <= value && value <= to_) xs_sorted
    in
    let cases =
      [ ("conj", of_list xs); ("lazy", roundtrip_set (of_list xs)) ]
    in
    List.iter
      (fun (method_name, set) ->
        let set_range = slice ~from_ ~to_ set in
        assert_equal_list
          ("stresstest-slice " ^ method_name ^ " slice")
          expected set_range;
        assert_equal_list
          ("stresstest-slice " ^ method_name ^ " slice_seq")
          expected
          (slice_seq ~from_ ~to_ set |> seq_to_list);
        assert_equal_list
          ("stresstest-slice " ^ method_name ^ " reverse view")
          (List.rev expected)
          (rslice ~from_:to_ ~to_:from_ set))
      cases
  done

let test_upstream_stresstest_rslice_parity () =
  for iteration = 0 to 19 do
    let len = 3000 in
    let xs = shuffled (irange 0 len) in
    let set = of_list xs in
    let from_ = len + 100 - (iteration mod 3) in
    let to_ = -100 + (iteration mod 5) in
    let expected = irange len 0 in
    assert_equal_list "stresstest-rslice returns descending full range" expected
      (rslice ~from_ ~to_ set);
    assert_equal_list "stresstest-rslice sequence reverse round-trips" expected
      (rslice_seq ~from_ ~to_ set |> seq_reverse |> seq_to_list |> List.rev)
  done

let test_upstream_stresstest_seek_parity () =
  for iteration = 0 to 15 do
    let size = 2000 in
    let xs =
      random_values (6000 + iteration)
        (1 + Random.State.int (Random.State.make [| 7000 + iteration |]) size)
        size
    in
    let xs_sorted = sorted_unique xs in
    let seek_to =
      Random.State.int (Random.State.make [| 8000 + iteration |]) size
    in
    let set = of_list xs_sorted in
    let expected_asc = List.filter (fun value -> value >= seek_to) xs_sorted in
    let expected_desc =
      xs_sorted |> List.filter (fun value -> value <= seek_to) |> List.rev
    in
    assert_equal_list "stresstest-seek asc" expected_asc
      (seq set |> seek seek_to |> seq_to_list);
    assert_equal_list "stresstest-seek asc near upper edge"
      (List.filter (fun value -> value >= size - 1) xs_sorted)
      (seq set |> seek (size - 1) |> seq_to_list);
    assert_equal_list "stresstest-seek desc" expected_desc
      (rseq set |> seek seek_to |> seq_to_list);
    assert_equal_list "stresstest-seek desc near lower edge"
      (List.filter (fun value -> value <= 1) xs_sorted |> List.rev)
      (rseq set |> seek 1 |> seq_to_list)
  done

let test_upstream_overflow_batched_insert_smoke () =
  let len = 12_000 in
  let part = len / 100 in
  let values = shuffled (irange 0 (len - 1)) in
  let rec partition acc current count = function
    | [] -> List.rev (if current = [] then acc else List.rev current :: acc)
    | value :: rest when count = part ->
        partition (List.rev current :: acc) [ value ] 1 rest
    | value :: rest -> partition acc (value :: current) (count + 1) rest
  in
  let batches = partition [] [] 0 values in
  let set =
    List.fold_left
      (fun set batch ->
        List.fold_left (fun set value -> add value set) set batch)
      (empty ()) batches
  in
  assert_equal_int "overflow batched insert count" len (count set);
  assert_equal_list "overflow batched insert can read first values" (irange 0 9)
    (take 10 (to_list set))

let test_storage_round_trip_and_stable_addresses () =
  let memory = Hashtbl.create 8 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 10) in
  let root, stored = store original in
  assert_equal_int "store writes the root once" 1 !writes;
  assert_equal_list "stored_addresses reports stored root" [ root ]
    (stored_addresses memory root);
  let same_root, stored_again = store stored in
  if same_root <> root then
    failwith "store should return the stable root address";
  assert_equal_int "storing an already stored set does not write again" 1
    !writes;
  (match restore ~cmp:compare storage root with
  | Some restored ->
      assert_equal_int "restore should not read before access" 0 !reads;
      assert_equal_list
        "restore should not mark addresses accessed before access" [] !accessed;
      assert_equal_list "restore round-trips stored values" (to_list original)
        (to_list restored)
  | None -> failwith "restore should find the stored root");
  assert_equal_int "accessing restored values reads the root once" 1 !reads;
  assert_equal_list "accessing restored values marks the root as accessed"
    [ root ] !accessed;
  let changed = add 101 stored_again in
  let changed_root, changed_stored = store changed in
  if changed_root <> root then
    failwith "modified stored set should rewrite its root in place";
  assert_equal_int "modified set rewrites the root in place" 2 !writes;
  assert_equal_list "stored_addresses reports the rewritten root" [ root ]
    (stored_addresses memory changed_root);
  let duplicate = add 101 changed_stored in
  let duplicate_root, _ = store duplicate in
  if duplicate_root <> changed_root then
    failwith "adding an existing value should keep the stored root";
  assert_equal_int "unchanged duplicate add does not write again" 2 !writes

let test_stored_count_uses_cached_size () =
  let memory = Hashtbl.create 16 in
  let reads = ref 0 in
  let accessed = ref [] in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let _, stored = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  reads := 0;
  accessed := [];
  assert_equal_int "stored count returns the cached set size" 101 (count stored);
  assert_equal_int "stored count should not restore stored nodes" 0 !reads;
  assert_equal_list "stored count should not mark stored nodes accessed" []
    !accessed;
  let removed = remove 50 stored in
  reads := 0;
  accessed := [];
  assert_equal_int "edited stored count updates the cached set size" 100
    (count removed);
  assert_equal_int "edited stored count should not restore stored nodes" 0
    !reads;
  assert_equal_list "edited stored count should not mark stored nodes accessed"
    [] !accessed

let count_restore_fixture values =
  let nodes = Hashtbl.create 64 in
  let writes = ref 0 and reads = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> string_of_int !writes in
          Hashtbl.replace nodes address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt nodes address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { branching_factor = 4; ref_type = Strong } in
  let root, _ = Pss.store (Pss.of_list_by ~settings ~storage values) in
  (settings, storage, root, reads)

let test_restore_known_count_is_lazy_and_tracks_edits () =
  let settings, storage, root, reads =
    count_restore_fixture (List.init 4096 Fun.id)
  in
  let restored = Option.get (Pss.restore ~count:4096 ~settings storage root) in
  if known_count restored <> Some 4096 then failwith "expected the supplied count";
  assert_equal_int "known-count restore is lazy" 0 !reads;
  List.iter
    (fun _ ->
      assert_equal_int "known restored count" 4096 (Pss.count restored);
      assert_equal_int "repeated count does not read nodes" 0 !reads)
    [ 1; 2 ];
  let added = Pss.add 4096 restored in
  let after_edit = !reads in
  if known_count added <> Some 4097 then failwith "unexpected count after insertion";
  assert_equal_int "cached add count" 4097 (Pss.count added);
  assert_equal_int "count after add does not read nodes" after_edit !reads;
  let duplicate = Pss.add 4096 added in
  let missing = Pss.remove (-1) duplicate in
  let removed = Pss.remove 10 missing in
  let after_edit = !reads in
  assert_equal_int "duplicate and missing deletion preserve count" 4097
    (Pss.count missing);
  assert_equal_int "successful deletion decrements count" 4096
    (Pss.count removed);
  assert_equal_int "edit counts do not read nodes" after_edit !reads;
  assert_equal_int "persistent original count" 4096 (Pss.count restored)

let test_restore_known_count_empty_and_invalid () =
  let settings, storage, root, reads = count_restore_fixture [] in
  let restored = Option.get (Pss.restore ~count:0 ~settings storage root) in
  assert_equal_int "empty restored count" 0 (Pss.count restored);
  assert_equal_int "empty count does not read nodes" 0 !reads;
  let absent = Pss.remove 1 restored in
  assert_equal_int "delete from empty count" 0 (Pss.count absent);
  let singleton = Pss.add 1 absent in
  assert_equal_int "add to restored empty count" 1 (Pss.count singleton);
  assert_equal_int "remove singleton count" 0
    (Pss.count (Pss.remove 1 singleton));
  let before = !reads in
  assert_raises_invalid_arg "negative known count" (fun () ->
      ignore (Pss.restore ~count:(-1) ~settings storage root));
  assert_equal_int "invalid count validation does not read nodes" before !reads

let test_restore_without_count_remains_compatible () =
  let settings, storage, root, reads =
    count_restore_fixture (List.init 100 Fun.id)
  in
  let restored = Option.get (Pss.restore ~settings storage root) in
  if known_count restored <> None then failwith "unexpected count without metadata";
  assert_equal_int "legacy restore remains lazy" 0 !reads;
  assert_equal_int "legacy restore computes actual count" 100
    (Pss.count restored);
  if !reads = 0 then failwith "legacy count should load stored nodes";
  assert_equal_int "legacy edited count" 99 (Pss.count (Pss.remove 10 restored))

let test_storage_uses_leaf_and_branch_nodes_for_large_sets () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, stored = store original in
  let root_addresses = stored_addresses memory root in
  assert_equal_int "large store writes leaf nodes plus a root branch" 5 !writes;
  assert_equal_list "stored_addresses returns the root followed by leaves"
    [ root; "node-1"; "node-2"; "node-3"; "node-4" ]
    root_addresses;
  (match Hashtbl.find_opt memory root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "root branch stores child max keys" [ 31; 63; 95; 100 ]
        (Array.to_list keys);
      assert_equal_list "root branch stores child addresses"
        [ "node-1"; "node-2"; "node-3"; "node-4" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "large root should be a branch node"
  | None -> failwith "large root address should be stored");
  assert_equal_int "large restore construction stays lazy" 0 !reads;
  (match restore ~cmp:compare storage root with
  | Some restored ->
      assert_equal_int "large restore does not read before access" 0 !reads;
      assert_equal_list "large restore round-trips values" (to_list original)
        (to_list restored)
  | None -> failwith "large restore should find the stored root");
  assert_equal_int "large restored access reads branch and leaves" 5 !reads;
  assert_equal_list "large restored access marks branch and leaves accessed"
    [ "node-4"; "node-3"; "node-2"; "node-1"; root ]
    !accessed;
  let appended = add 101 stored in
  let appended_root, _ = store appended in
  if appended_root <> root then
    failwith "appending to a stored set should rewrite its root in place";
  assert_equal_int "append rewrites one leaf and the root branch in place" 7
    !writes;
  assert_equal_list "append reuses unchanged leaf addresses"
    [ root; "node-1"; "node-2"; "node-3"; "node-4" ]
    (stored_addresses memory appended_root);
  match Hashtbl.find_opt memory appended_root with
  | Some (Branch (_, child_addresses)) ->
      assert_equal_list "appended root reuses unchanged leaves"
        [ "node-1"; "node-2"; "node-3"; "node-4" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "appended root should be a branch node"
  | None -> failwith "appended root address should be stored"

let test_storage_remove_preserves_unchanged_leaf_addresses () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, stored = store original in
  assert_equal_int "large store writes leaf nodes plus a root" 5 !writes;
  let removed = remove 50 stored in
  let removed_root, removed_stored = store removed in
  if removed_root <> root then
    failwith "removing a value should rewrite the root in place";
  assert_equal_int "removing from one leaf rewrites one leaf and one root" 7
    !writes;
  assert_equal_list "remove reuses unchanged leaf addresses"
    [ root; "node-1"; "node-2"; "node-3"; "node-4" ]
    (stored_addresses memory removed_root);
  (match Hashtbl.find_opt memory removed_root with
  | Some (Branch (_, child_addresses)) ->
      assert_equal_list "removed root points at unchanged sibling leaves"
        [ "node-1"; "node-2"; "node-3"; "node-4" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "removed root should be a branch node"
  | None -> failwith "removed root address should be stored");
  (match Hashtbl.find_opt memory "node-2" with
  | Some (Leaf values) ->
      assert_equal_list "changed leaf only drops the removed value"
        (irange 32 49 @ irange 51 63)
        (Array.to_list values)
  | Some _ -> failwith "changed node should be a leaf"
  | None -> failwith "changed leaf address should be stored");
  assert_equal_list "removed stored set keeps sorted values"
    (irange 0 49 @ irange 51 100)
    (to_list removed_stored)

let test_remove_collapses_single_child_roots () =
  let settings = { default_settings with branching_factor = 4 } in
  let memory = Hashtbl.create 128 in
  let storage =
    {
      store_node =
        (fun ?address:_ node ->
          let address = string_of_int (Hashtbl.length memory) in
          Hashtbl.add memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = ignore;
    }
  in
  let initial = of_list_by ~settings ~storage (irange 0 63) in
  let check_root set =
    let address, _ = store set in
    (match Hashtbl.find memory address with
    | Branch (_, [| _ |]) -> failwith "root still has only one child"
    | _ -> ());
    Option.get (restore ~settings storage address)
  in
  let shrink reopen =
    let rec loop n set =
      let restored = check_root set in
      assert_equal_list "remaining values after reopen" (irange n 63)
        (to_list restored);
      if n < 63 then loop (n + 1) (remove n (if reopen then restored else set))
    in
    loop 0 initial
  in
  shrink false;
  shrink true;
  assert_equal_list "original snapshot remains intact" (irange 0 63)
    (to_list initial)

let test_storage_remove_borrows_from_right_sibling () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { default_settings with branching_factor = 4 } in
  let _, stored =
    store (of_list_by ~storage ~settings ~cmp:compare (irange 0 7))
  in
  let rebalanced = stored |> remove 0 |> remove 1 |> remove 2 in
  let rebalanced_root, rebalanced_stored = store rebalanced in
  assert_equal_list "rebalanced remove keeps sorted values" (irange 3 7)
    (to_list rebalanced_stored);
  match Hashtbl.find_opt memory rebalanced_root with
  | Some (Branch (_, [| left_address; right_address |])) -> (
      match
        ( Hashtbl.find_opt memory left_address,
          Hashtbl.find_opt memory right_address )
      with
      | Some (Leaf left), Some (Leaf right) ->
          assert_equal_list "underfull left leaf borrows from right sibling"
            [ 3; 4 ] (Array.to_list left);
          assert_equal_list "right sibling keeps the remaining upper values"
            [ 5; 6; 7 ] (Array.to_list right)
      | _ -> failwith "rebalanced children should be leaves")
  | Some _ -> failwith "rebalanced root should keep two leaf children"
  | None -> failwith "rebalanced root should be stored"

let test_nested_storage_remove_borrows_branch_from_right_sibling () =
  let memory = Hashtbl.create 128 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { default_settings with branching_factor = 4 } in
  let _, stored =
    store (of_list_by ~storage ~settings ~cmp:compare (irange 0 63))
  in
  let rebalanced =
    List.fold_left (fun set value -> remove value set) stored (irange 0 11)
  in
  let rebalanced_root, rebalanced_stored = store rebalanced in
  assert_equal_list "nested rebalanced remove keeps sorted values"
    (irange 12 63)
    (to_list rebalanced_stored);
  match Hashtbl.find_opt memory rebalanced_root with
  | Some (Branch (_, child_addresses)) when Array.length child_addresses >= 2 -> (
      let first_branch = child_addresses.(0) in
      let second_branch = child_addresses.(1) in
      match
        ( Hashtbl.find_opt memory first_branch,
          Hashtbl.find_opt memory second_branch )
      with
      | Some (Branch (first_keys, _)), Some (Branch (second_keys, _)) ->
          assert_equal_int
            "underfull branch borrows one child from right sibling" 2
            (Array.length first_keys);
          assert_equal_int "right branch keeps the remaining children" 3
            (Array.length second_keys)
      | _ -> failwith "rebalanced root children should be branches")
  | Some _ -> failwith "nested rebalanced root should be a branch"
  | None -> failwith "nested rebalanced root should be stored"

let test_storage_add_preserves_unchanged_leaf_addresses () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let original =
    of_list_by ~storage ~cmp:compare (irange 0 49 @ irange 51 100)
  in
  let root, stored = store original in
  assert_equal_int "large gapped store writes leaf nodes plus a root" 5 !writes;
  let added = add 50 stored in
  let added_root, added_stored = store added in
  if added_root <> root then
    failwith "adding a value should rewrite the root in place";
  assert_equal_int
    "adding into one full leaf rewrites split leaves and one root" 8 !writes;
  assert_equal_list "add reuses unaffected leaf addresses"
    [ root; "node-1"; "node-2"; "node-7"; "node-3"; "node-4" ]
    (stored_addresses memory added_root);
  (match Hashtbl.find_opt memory added_root with
  | Some (Branch (_, child_addresses)) ->
      assert_equal_list "added root points at reused sibling leaves"
        [ "node-1"; "node-2"; "node-7"; "node-3"; "node-4" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "added root should be a branch node"
  | None -> failwith "added root address should be stored");
  (match
     (Hashtbl.find_opt memory "node-2", Hashtbl.find_opt memory "node-7")
   with
  | Some (Leaf left), Some (Leaf right) ->
      assert_equal_list "split left leaf contains the lower local values"
        (irange 32 47) (Array.to_list left);
      assert_equal_list "split right leaf contains the upper local values"
        (irange 48 64) (Array.to_list right)
  | _ -> failwith "changed leaf should split into two new leaves");
  assert_equal_list "added stored set keeps sorted values" (irange 0 100)
    (to_list added_stored)

let test_restored_add_preserves_unchanged_leaf_addresses_lazily () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, _ = store original in
  reads := 0;
  accessed := [];
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let appended = add 101 restored in
  assert_equal_int "restored add should read only root and target leaf" 2 !reads;
  assert_equal_list "restored add should access only root and target leaf"
    [ "node-4"; root ] !accessed;
  let appended_root, appended_stored = store appended in
  if appended_root <> root then
    failwith "restored add should rewrite the root in place";
  assert_equal_int
    "restored add should rewrite one changed leaf and the root" 7 !writes;
  assert_equal_list "restored add reuses unchanged leaf addresses"
    [ root; "node-1"; "node-2"; "node-3"; "node-4" ]
    (stored_addresses memory appended_root);
  assert_equal_list "restored add keeps sorted values" (irange 0 101)
    (to_list appended_stored)

let test_chained_restored_adds_keep_edit_path_without_rebuilding () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  reads := 0;
  accessed := [];
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let appended_once = add 101 restored in
  assert_equal_int "first restored add reads root and target leaf" 2 !reads;
  assert_equal_list "first restored add accesses root and target leaf"
    [ "node-4"; root ] !accessed;
  reads := 0;
  accessed := [];
  let appended_twice = add 102 appended_once in
  assert_equal_int
    "second add should update the edited leaf without reading siblings" 0 !reads;
  assert_equal_list "second add should not access stored siblings" [] !accessed;
  reads := 0;
  accessed := [];
  let appended_duplicate = add 102 appended_twice in
  assert_equal_int
    "duplicate add should check the edited leaf without reading siblings" 0
    !reads;
  assert_equal_list "duplicate add should not access stored siblings" []
    !accessed;
  let appended_root, appended_stored = store appended_duplicate in
  if appended_root <> root then
    failwith "chained restored adds should rewrite the root in place";
  assert_equal_int
    "chained restored adds should rewrite one final leaf and the root" 7
    !writes;
  assert_equal_list "chained restored adds reuse unchanged leaf addresses"
    [ root; "node-1"; "node-2"; "node-3"; "node-4" ]
    (stored_addresses memory appended_root);
  assert_equal_list "chained restored adds keep sorted values" (irange 0 102)
    (to_list appended_stored)

let test_restored_remove_preserves_unchanged_leaf_addresses_lazily () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, _ = store original in
  reads := 0;
  accessed := [];
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let removed = remove 50 restored in
  assert_equal_int "restored remove should read only root and target leaf" 2
    !reads;
  assert_equal_list "restored remove should access only root and target leaf"
    [ "node-2"; root ] !accessed;
  let removed_root, removed_stored = store removed in
  if removed_root <> root then
    failwith "restored remove should rewrite the root in place";
  assert_equal_int
    "restored remove should rewrite one changed leaf and the root" 7 !writes;
  assert_equal_list "restored remove reuses unchanged leaf addresses"
    [ root; "node-1"; "node-2"; "node-3"; "node-4" ]
    (stored_addresses memory removed_root);
  assert_equal_list "restored remove keeps sorted values"
    (irange 0 49 @ irange 51 100)
    (to_list removed_stored)

let test_restored_mem_reads_only_needed_leaves () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, _ = store original in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  if not (mem 5 restored) then
    failwith "mem should find values in a restored set";
  assert_equal_int "restored mem should read only root and matching leaf" 2
    !reads;
  assert_equal_list "restored mem should access only root and matching leaf"
    [ "node-1"; root ] !accessed;
  reads := 0;
  accessed := [];
  if not (mem 40 restored) then
    failwith "mem should find values after skipping earlier leaves";
  assert_equal_int
    "restored mem should reuse the storage-cached root and read only the \
     matching later leaf"
    1 !reads;
  assert_equal_list
    "restored mem should only mark the cache-missed later leaf accessed"
    [ "node-2" ] !accessed;
  reads := 0;
  accessed := [];
  if mem (-1) restored then
    failwith "mem should reject values below the first leaf";
  assert_equal_int "restored mem lower miss should reuse storage-cached nodes" 0
    !reads;
  assert_equal_list
    "restored mem lower miss should not mark storage-cached nodes accessed" []
    !accessed

let test_restored_tree_refs_cache_repeated_access () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let appended = add 101 restored in
  reads := 0;
  accessed := [];
  if not (mem 5 appended) then
    failwith "mem should find storage-cached ref values";
  assert_equal_int "first ref mem restores the unchanged leaf once" 1 !reads;
  assert_equal_list "first ref mem accesses the unchanged leaf" [ "node-1" ]
    !accessed;
  reads := 0;
  accessed := [];
  if not (mem 5 appended) then
    failwith "mem should find values from storage-cached refs";
  assert_equal_int "second ref mem should reuse the storage-cached leaf" 0
    !reads;
  assert_equal_list "second ref mem should not mark cached storage accessed" []
    !accessed

let test_restored_mem_uses_binary_search_inside_stored_nodes () =
  let memory = Hashtbl.create 128 in
  let writes = ref 0 in
  let comparisons = ref 0 in
  let cmp left right =
    incr comparisons;
    compare left right
  in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let settings = { default_settings with branching_factor = 64 } in
  let root, _ =
    store (of_sorted_array_by ~storage ~settings ~cmp (Array.init 4_096 Fun.id))
  in
  comparisons := 0;
  let restored =
    match restore ~settings ~cmp storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  if not (mem 4_095 restored) then
    failwith "mem should find the final value in a restored set";
  if !comparisons > 40 then
    failf
      "restored mem should binary-search stored branch keys and leaf values: \
       %d comparisons"
      !comparisons

let test_restored_slice_reads_only_overlapping_leaves () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, _ = store original in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  assert_equal_list "restored slice returns values from one leaf" (irange 40 42)
    (slice ~from_:40 ~to_:42 restored);
  assert_equal_int "restored slice should read root and one overlapping leaf" 2
    !reads;
  assert_equal_list "restored slice should access only root and one leaf"
    [ "node-2"; root ] !accessed;
  reads := 0;
  accessed := [];
  assert_equal_list "restored slice returns values across adjacent leaves"
    (irange 62 65)
    (slice ~from_:62 ~to_:65 restored);
  assert_equal_int
    "restored slice across boundary should reuse storage-cached root and first \
     leaf"
    1 !reads;
  assert_equal_list
    "restored slice across boundary should only mark the cache-missed leaf \
     accessed"
    [ "node-3" ] !accessed

let test_restored_reverse_slice_reads_only_overlapping_leaves () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let root, _ = store original in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  assert_equal_list "restored reverse slice returns values from one leaf"
    (irange 42 40)
    (rslice ~from_:42 ~to_:40 restored);
  assert_equal_int
    "restored reverse slice should read root and one overlapping leaf" 2 !reads;
  assert_equal_list
    "restored reverse slice should access only root and one leaf"
    [ "node-2"; root ] !accessed;
  reads := 0;
  accessed := [];
  assert_equal_list
    "restored reverse slice returns values across adjacent leaves"
    (irange 65 62)
    (rslice ~from_:65 ~to_:62 restored);
  assert_equal_int
    "restored reverse slice across boundary should reuse storage-cached root \
     and first leaf"
    1 !reads;
  assert_equal_list
    "restored reverse slice across boundary should only mark the cache-missed \
     leaf accessed"
    [ "node-3" ] !accessed

let test_restored_reverse_slice_avoids_branch_annotation_list () =
  let memory = Hashtbl.create 4097 in
  let keys = irange 0 4095 in
  let child_addresses =
    List.map
      (fun value ->
        let address = "leaf-" ^ string_of_int value in
        Hashtbl.add memory address (Leaf [| value |]);
        address)
      keys
  in
  Hashtbl.add memory "root" (Branch (Array.of_list keys, Array.of_list child_addresses));
  let storage =
    {
      store_node = (fun ?address:_ _ -> invalid_arg "test storage is read-only");
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let restored =
    match restore ~cmp:compare storage "root" with
    | Some restored -> restored
    | None -> failwith "restore should find the wide stored root"
  in
  Gc.compact ();
  let before = Gc.allocated_bytes () in
  assert_equal_list "wide restored reverse slice returns the final value"
    [ 4095 ]
    (rslice ~from_:4095 ~to_:4095 restored);
  let after = Gc.allocated_bytes () in
  let allocated = after -. before in
  if allocated > 120_000. then
    failf "reverse deferred slice should not annotate every branch child: %.0f"
      allocated

let test_restored_seq_seek_is_lazy () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let sequence = seq restored in
  assert_equal_int "seq construction should not read restored storage" 0 !reads;
  assert_equal_list "seq construction should not access restored storage" []
    !accessed;
  assert_equal_list "seeked restored seq returns the requested suffix"
    (irange 40 100)
    (sequence |> seek 40 |> seq_to_list);
  assert_equal_int "seeked restored seq should skip leaves before the seek key"
    4 !reads;
  assert_equal_list "seeked restored seq should access root and suffix leaves"
    [ "node-4"; "node-3"; "node-2"; root ]
    !accessed

let test_restored_rseq_seek_is_lazy () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let sequence = rseq restored in
  assert_equal_int "rseq construction should not read restored storage" 0 !reads;
  assert_equal_list "rseq construction should not access restored storage" []
    !accessed;
  assert_equal_list "seeked restored rseq returns the requested suffix"
    (irange 65 0)
    (sequence |> seek 65 |> seq_to_list);
  assert_equal_int "seeked restored rseq should skip leaves above the seek key"
    4 !reads;
  assert_equal_list "seeked restored rseq should access root and suffix leaves"
    [ "node-1"; "node-2"; "node-3"; root ]
    !accessed

let test_restored_slice_seq_construction_is_lazy () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let sequence = slice_seq ~from_:40 ~to_:65 restored in
  assert_equal_int "slice_seq construction should not read restored storage" 0
    !reads;
  assert_equal_list "slice_seq construction should not access restored storage"
    [] !accessed;
  assert_equal_list "seeked restored slice_seq stays inside the original slice"
    (irange 62 65)
    (sequence |> seek 62 |> seq_to_list);
  assert_equal_int
    "seeked restored slice_seq should read only overlapping suffix leaves" 3
    !reads;
  assert_equal_list
    "seeked restored slice_seq should access root and overlapping suffix leaves"
    [ "node-3"; "node-2"; root ]
    !accessed

let test_restored_rslice_seq_construction_is_lazy () =
  let memory = Hashtbl.create 16 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 100)) in
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let sequence = rslice_seq ~from_:65 ~to_:40 restored in
  assert_equal_int "rslice_seq construction should not read restored storage" 0
    !reads;
  assert_equal_list "rslice_seq construction should not access restored storage"
    [] !accessed;
  assert_equal_list "seeked restored rslice_seq stays inside the original slice"
    (irange 42 40)
    (sequence |> seek 42 |> seq_to_list);
  assert_equal_int
    "seeked restored rslice_seq should read only overlapping suffix leaf" 2
    !reads;
  assert_equal_list
    "seeked restored rslice_seq should access root and overlapping suffix leaf"
    [ "node-2"; root ] !accessed

let test_storage_uses_nested_branch_nodes_for_very_large_sets () =
  let memory = Hashtbl.create 64 in
  let writes = ref 0 in
  let reads = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 1055) in
  let root, _ = store original in
  assert_equal_int
    "very large store writes leaves, intermediate branches, and root" 36 !writes;
  if root <> "node-36" then
    failwith "very large root should be written after intermediate branches";
  assert_equal_int "stored_addresses includes root and every stored descendant"
    36
    (List.length (stored_addresses memory root));
  (match Hashtbl.find_opt memory root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "root branch stores intermediate max keys"
        [ 1023; 1055 ] (Array.to_list keys);
      assert_equal_list "root branch points to intermediate branches"
        [ "node-33"; "node-35" ] (Array.to_list child_addresses)
  | Some _ -> failwith "very large root should be a branch node"
  | None -> failwith "very large root address should be stored");
  (match Hashtbl.find_opt memory "node-33" with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "first intermediate branch stores leaf max keys"
        (List.init 32 (fun index -> ((index + 1) * 32) - 1))
        (Array.to_list keys);
      assert_equal_list
        "first intermediate branch points to the first leaf group"
        (List.init 32 (fun index -> "node-" ^ string_of_int (index + 1)))
        (Array.to_list child_addresses)
  | Some _ -> failwith "first intermediate node should be a branch"
  | None -> failwith "first intermediate branch should be stored");
  (match Hashtbl.find_opt memory "node-35" with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list
        "second intermediate branch stores remaining leaf max key" [ 1055 ] (Array.to_list keys);
      assert_equal_list
        "second intermediate branch points to the remaining leaf" [ "node-34" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "second intermediate node should be a branch"
  | None -> failwith "second intermediate branch should be stored");
  (match restore ~cmp:compare storage root with
  | Some restored ->
      assert_equal_int "very large restore stays lazy before access" 0 !reads;
      assert_equal_list "very large restore round-trips values"
        (to_list original) (to_list restored)
  | None -> failwith "very large restore should find the stored root");
  assert_equal_int "very large restored access reads every branch and leaf" 36
    !reads

let test_storage_addresses_visit_stored_descendants () =
  let make_storage () =
    let memory = Hashtbl.create 128 in
    let writes = ref 0 in
    let reads = ref 0 in
    let storage =
      {
        store_node =
          (fun ?address:given_address node ->
            incr writes;
            let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
            Hashtbl.replace memory address node;
            address);
        restore_node =
          (fun address ->
            incr reads;
            Hashtbl.find_opt memory address);
        accessed = (fun _ -> ());
      }
    in
    (memory, storage)
  in
  let memory, storage = make_storage () in
  let shallow_original = of_list_by ~storage ~cmp:compare (irange 0 100) in
  let shallow_root, _ = store shallow_original in
  (match restore ~cmp:compare storage shallow_root with
  | Some _ -> ()
  | None -> failwith "restore should return shallow stored set");
  assert_equal_string_list
    "restored shallow stored_addresses should include root and leaf addresses"
    [ shallow_root; "node-1"; "node-2"; "node-3"; "node-4" ]
    (stored_addresses memory shallow_root);
  let memory, storage = make_storage () in
  let nested_original = of_list_by ~storage ~cmp:compare (irange 0 1055) in
  let nested_root, _ = store nested_original in
  if List.length (stored_addresses memory nested_root) <> 36 then
    failwith
      "stored nested stored_addresses should include every stored descendant";
  (match restore ~cmp:compare storage nested_root with
  | Some _ -> ()
  | None -> failwith "restore should return nested stored set");
  assert_equal_string_list
    "restored nested stored_addresses should include root, branch, and leaf \
     addresses"
    ([ "node-36"; "node-33" ]
    @ List.init 32 (fun index -> "node-" ^ string_of_int (index + 1))
    @ [ "node-35"; "node-34" ])
    (stored_addresses memory nested_root)

let test_nested_storage_remove_reuses_unchanged_branch_addresses () =
  let memory = Hashtbl.create 64 in
  let writes = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node = (fun address -> Hashtbl.find_opt memory address);
      accessed = (fun _ -> ());
    }
  in
  let original = of_list_by ~storage ~cmp:compare (irange 0 1055) in
  let root, stored = store original in
  if root <> "node-36" then failwith "initial nested root should be node-36";
  let removed = remove 50 stored in
  let removed_root, removed_stored = store removed in
  if removed_root <> root then
    failwith "nested remove should rewrite the root in place";
  assert_equal_int "nested remove rewrites changed leaf, one branch, and root"
    39 !writes;
  (match Hashtbl.find_opt memory removed_root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list "nested remove root keeps old second branch max key"
        [ 1023; 1055 ] (Array.to_list keys);
      assert_equal_string_list "nested remove root reuses both branch addresses"
        [ "node-33"; "node-35" ] (Array.to_list child_addresses)
  | Some _ -> failwith "nested remove root should be a branch"
  | None -> failwith "nested remove root should be stored");
  (match Hashtbl.find_opt memory "node-33" with
  | Some (Branch (_, child_addresses)) ->
      let expected =
        List.init 32 (fun index -> "node-" ^ string_of_int (index + 1))
      in
      assert_equal_list "nested remove rewrites the changed leaf in place"
        expected (Array.to_list child_addresses)
  | Some _ -> failwith "nested remove first branch should be a branch"
  | None -> failwith "nested remove changed branch should be stored");
  assert_equal_list "nested remove keeps sorted values"
    (irange 0 49 @ irange 51 1055)
    (to_list removed_stored)

let test_restored_nested_remove_reuses_unchanged_branch_addresses_lazily () =
  let memory = Hashtbl.create 64 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let root, _ = store (of_list_by ~storage ~cmp:compare (irange 0 1055)) in
  reads := 0;
  accessed := [];
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let removed = remove 50 restored in
  assert_equal_int
    "restored nested remove should read root, changed branch, and changed leaf"
    3 !reads;
  assert_equal_list "restored nested remove should access only the changed path"
    [ "node-2"; "node-33"; root ]
    !accessed;
  let removed_root, removed_stored = store removed in
  if removed_root <> root then
    failwith "restored nested remove should rewrite the root in place";
  assert_equal_int
    "restored nested remove rewrites changed leaf, one branch, and root" 39
    !writes;
  (match Hashtbl.find_opt memory removed_root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list
        "restored nested remove root keeps old second branch max key"
        [ 1023; 1055 ] (Array.to_list keys);
      assert_equal_list
        "restored nested remove root reuses both branch addresses"
        [ "node-33"; "node-35" ] (Array.to_list child_addresses)
  | Some _ -> failwith "restored nested remove root should be a branch"
  | None -> failwith "restored nested remove root should be stored");
  assert_equal_list "restored nested remove keeps sorted values"
    (irange 0 49 @ irange 51 1055)
    (to_list removed_stored)

let test_restored_nested_add_reuses_unchanged_branch_addresses_lazily () =
  let memory = Hashtbl.create 64 in
  let writes = ref 0 in
  let reads = ref 0 in
  let accessed = ref [] in
  let storage =
    {
      store_node =
        (fun ?address:given_address node ->
          incr writes;
          let address = match given_address with Some a -> a | None -> "node-" ^ string_of_int !writes in
          Hashtbl.replace memory address node;
          address);
      restore_node =
        (fun address ->
          incr reads;
          Hashtbl.find_opt memory address);
      accessed = (fun address -> accessed := address :: !accessed);
    }
  in
  let original_values = irange 0 49 @ irange 51 1055 in
  let root, _ = store (of_list_by ~storage ~cmp:compare original_values) in
  reads := 0;
  accessed := [];
  let restored =
    match restore ~cmp:compare storage root with
    | Some restored -> restored
    | None -> failwith "restore should find the stored root"
  in
  let added = add 50 restored in
  assert_equal_int
    "restored nested add should read root, changed branch, and changed leaf" 3
    !reads;
  assert_equal_list "restored nested add should access only the changed path"
    [ "node-2"; "node-33"; root ]
    !accessed;
  let added_root, added_stored = store added in
  if added_root <> root then
    failwith "restored nested add should rewrite the root in place";
  assert_equal_int
    "restored nested add rewrites split leaves, split branches, and root" 41
    !writes;
  (match Hashtbl.find_opt memory added_root with
  | Some (Branch (keys, child_addresses)) ->
      assert_equal_list
        "restored nested add root updates split first branch max keys"
        [ 480; 1024; 1055 ] (Array.to_list keys);
      assert_equal_list
        "restored nested add root reuses first and second branch addresses"
        [ "node-33"; "node-40"; "node-35" ]
        (Array.to_list child_addresses)
  | Some _ -> failwith "restored nested add root should be a branch"
  | None -> failwith "restored nested add root should be stored");
  assert_equal_list "restored nested add keeps sorted values" (irange 0 1055)
    (to_list added_stored)

let test_tree_slice_to_seq_seeks_lazily () =
  let comparisons = ref 0 in
  let cmp left right =
    incr comparisons;
    compare left right
  in
  let set = of_list_by ~cmp (irange 0 10_000) in
  comparisons := 0;
  let seq = slice_seq ~from_:5_000 ~to_:9_000 set |> to_seq in
  (match Seq.uncons seq with
  | Some (first, _) ->
      assert_equal_int "tree slice sequence starts at lower bound" 5_000 first
  | None -> failwith "tree slice sequence should return a first value");
  if !comparisons > 1_000 then
    failf
      "tree slice sequence should seek through branch bounds instead of \
       scanning the prefix: %d comparisons"
      !comparisons

let test_tree_slice_to_seq_does_not_recheck_bounds_per_value () =
  let comparisons = ref 0 in
  let cmp left right =
    incr comparisons;
    compare left right
  in
  let set = of_list_by ~cmp (irange 0 10_000) in
  comparisons := 0;
  let count =
    slice_seq ~from_:5_000 ~to_:9_000 set
    |> to_seq
    |> Seq.fold_left (fun count _ -> count + 1) 0
  in
  assert_equal_int "tree slice sequence returns the full requested range" 4_001
    count;
  if !comparisons > 1_000 then
    failf
      "tree slice sequence should not recheck slice bounds for every yielded \
       value: %d comparisons"
      !comparisons

let test_add_sorted_array_and_add_array () =
  (* empty set bulk build *)
  let s0 = Pss.add_sorted_array [| 1; 2; 2; 4; 6; 6; 9 |] (empty ()) |> validate_set in
  assert_equal_list "add_sorted_array on empty deduplicates"
    [ 1; 2; 4; 6; 9 ] (to_list s0);
  assert_equal_int "add_sorted_array count on empty" 5 (count s0);
  (* merging into existing tree preserves old snapshot and invariants *)
  let s1 = Pss.add_sorted_array [| 0; 2; 3; 5; 9; 10 |] s0 |> validate_set in
  assert_equal_list "add_sorted_array preserves prior snapshot"
    [ 1; 2; 4; 6; 9 ] (to_list s0);
  assert_equal_list "add_sorted_array merges without duplicates"
    [ 0; 1; 2; 3; 4; 5; 6; 9; 10 ] (to_list s1);
  assert_equal_int "add_sorted_array updates count" 9 (count s1);
  (* large batch merge into small multi-level tree with small branching factor *)
  let small_settings = { default_settings with branching_factor = 4 } in
  let base =
    of_list_by ~settings:small_settings ~cmp:compare
      (List.init 25 (fun i -> i * 10))
  in
  let batch = Array.init 500 (fun i -> i) in
  let merged = Pss.add_sorted_array batch base |> validate_set in
  assert_equal_int "large batch merge count" 500 (count merged);
  assert_equal_list "large batch merge elements" (irange 0 499) (to_list merged);
  (* unsorted add_array with duplicates *)
  let unsorted = [| 42; 7; 19; 7; 100; 0; 42; 3 |] in
  let s_arr = Pss.add_array unsorted (empty ()) |> validate_set in
  assert_equal_list "add_array sorts and deduplicates"
    [ 0; 3; 7; 19; 42; 100 ] (to_list s_arr);
  (* storage-backed deferred restore + batch merge + store roundtrip *)
  let memory = Hashtbl.create 64 in
  let next_addr = ref 0 in
  let storage =
    {
      store_node =
        (fun ?address node ->
          let addr =
            match address with
            | Some addr -> addr
            | None ->
                incr next_addr;
                string_of_int !next_addr
          in
          Hashtbl.replace memory addr node;
          addr);
      restore_node = (fun addr -> Hashtbl.find_opt memory addr);
      accessed = (fun _ -> ());
    }
  in
  let stored_base =
    of_list_by ~settings:small_settings ~storage ~cmp:compare (irange 0 60)
  in
  let root_addr, _ = store stored_base in
  let restored =
    match Pss.restore ~count:61 ~settings:small_settings ~cmp:compare storage root_addr with
    | Some s -> s
    | None -> failwith "restore failed"
  in
  let updated =
    Pss.add_sorted_array (Array.init 100 (fun i -> i + 30)) restored
    |> validate_set
  in
  assert_equal_int "restored batch merge count" 130 (count updated);
  assert_equal_list "restored batch merge elements" (irange 0 129) (to_list updated);
  let next_addr, _ = store updated in
  (match restore ~settings:small_settings ~cmp:compare storage next_addr with
   | Some reopened ->
       let reopened = validate_set reopened in
       assert_equal_list "reopened batch merge elements" (irange 0 129) (to_list reopened)
   | None -> failwith "reopen after batch merge failed");
  (* add_sorted_array onto a restored empty leaf root *)
  let empty_stored = Pss.empty_by ~settings:small_settings ~storage ~cmp:compare () in
  let empty_addr, _ = store empty_stored in
  let empty_restored =
    match
      Pss.restore ~count:0 ~settings:small_settings ~cmp:compare storage
        empty_addr
    with
    | Some s -> s
    | None -> failwith "restore empty failed"
  in
  let filled =
    Pss.add_sorted_array [| 10; 20; 30; 40; 50 |] empty_restored
    |> validate_set
  in
  assert_equal_int "restored empty batch merge count" 5 (count filled);
  assert_equal_list "restored empty batch merge elements"
    [ 10; 20; 30; 40; 50 ] (to_list filled);
  (* iter_range and fold_range parity on pure and deferred trees *)
  let acc = ref [] in
  Pss.iter_range ~from_:15 ~to_:45 (fun x -> acc := x :: !acc) updated;
  assert_equal_list "iter_range pure" (irange 15 45) (List.rev !acc);
  let folded =
    Pss.fold_range ~from_:15 ~to_:45 (fun a x -> x :: a) [] updated
    |> List.rev
  in
  assert_equal_list "fold_range pure" (irange 15 45) folded;
  (match restore ~settings:small_settings ~cmp:compare storage next_addr with
   | Some deferred ->
       let dacc = ref [] in
       Pss.iter_range ~from_:20 ~to_:35 (fun x -> dacc := x :: !dacc) deferred;
       assert_equal_list "iter_range deferred" (irange 20 35) (List.rev !dacc);
       let dfolded =
         Pss.fold_range ~from_:20 ~to_:35 (fun a x -> x :: a) [] deferred
         |> List.rev
       in
       assert_equal_list "fold_range deferred" (irange 20 35) dfolded
   | None -> failwith "restore for iter_range failed")

let test_seek_with_slice_comparator () =
  let lo = (1, 999) and hi = (2, 999) in
  let prefix left right =
    if left == lo || left == hi then failwith "slice bound on the left";
    Int.compare (fst left) (fst right)
  in
  let items = [ (0, 0); (1, 10); (1, 20); (2, 10); (2, 20); (3, 10) ] in
  let check label expected sequence =
    assert_equal_list label expected (seq_to_list sequence);
    assert_equal_list label expected (List.of_seq (to_seq sequence));
    assert_equal_list label (List.rev expected)
      (fold_seq (fun acc value -> value :: acc) [] sequence)
  in
  let test set =
    let asc = slice_seq ~from_:lo ~to_:hi ~cmp:prefix set in
    let desc = rslice_seq ~from_:hi ~to_:lo ~cmp:prefix set in
    check "seek compares full keys inside a prefix" [ (1, 20); (2, 10); (2, 20) ]
      (seek (1, 15) asc);
    check "seek keeps the lower prefix" [ (1, 10); (1, 20); (2, 10); (2, 20) ]
      (seek (0, 0) asc);
    check "reverse seek keeps the lower prefix" [ (2, 10); (1, 20); (1, 10) ]
      (seek (2, 15) desc);
    check "opposite seeks intersect" [ (2, 10); (1, 20) ]
      (asc |> seek (1, 15) |> seq_reverse |> seek (2, 15));
    check "seeks cannot reopen a slice" []
      (asc |> seek (3, 10) |> seek (1, 10))
  in
  let settings = { default_settings with branching_factor = 2 } in
  test (of_list_by ~settings ~cmp:compare items);
  let memory = Hashtbl.create 16 and reads = ref 0 in
  let storage =
    { store_node = (fun ?address:_ node ->
        let id = string_of_int (Hashtbl.length memory) in
        Hashtbl.add memory id node;
        id)
    ; restore_node = (fun id -> incr reads; Hashtbl.find_opt memory id)
    ; accessed = ignore
    }
  in
  let root, _ = store (of_list_by ~settings ~storage ~cmp:compare items) in
  let restored = Option.get (restore ~settings ~cmp:compare storage root) in
  let sequence = slice_seq ~from_:lo ~to_:hi ~cmp:prefix restored |> seek (2, 10) in
  assert_equal_int "seek stays lazy" 0 !reads;
  check "seek restored prefix" [ (2, 10); (2, 20) ] sequence;
  test restored

let test_slice_asymmetric_bound_comparator () =
  let cmp_pair (k1, t1) (k2, t2) =
    let c = Int.compare k1 k2 in
    if c <> 0 then c else Int.compare t1 t2
  in
  let items = List.init 200 (fun i -> (i, 100)) in
  let set =
    of_list_by ~settings:{ default_settings with branching_factor = 4 }
      ~cmp:cmp_pair items
  in
  (* Matches DataScript's find_active_datom_by_fact_in: only treats [right == bound]
     as ignoring the secondary timestamp field, and tests the max element whose
     stored timestamp (100) is smaller than the probe's timestamp (999999). *)
  let bound = (199, 999_999) in
  let asym_cmp left right =
    if left == bound then failwith "slice comparator must pass (tree_key, bound)";
    if right == bound then Int.compare (fst left) (fst right)
    else cmp_pair left right
  in
  assert_equal_list "slice passes (tree_key, bound) on max element"
    [ (199, 100) ] (slice ~from_:bound ~to_:bound ~cmp:asym_cmp set);
  assert_equal_list "rslice passes (tree_key, bound) on max element"
    [ (199, 100) ] (rslice ~from_:bound ~to_:bound ~cmp:asym_cmp set);
  let iter_acc = ref [] in
  Pss.iter_range ~from_:bound ~to_:bound ~cmp:asym_cmp
    (fun x -> iter_acc := x :: !iter_acc) set;
  assert_equal_list "iter_range passes (tree_key, bound)"
    [ (199, 100) ] !iter_acc;
  let fold_acc =
    Pss.fold_range ~from_:bound ~to_:bound ~cmp:asym_cmp
      (fun acc x -> x :: acc) [] set
  in
  assert_equal_list "fold_range passes (tree_key, bound)"
    [ (199, 100) ] fold_acc;
  List.iter
    (fun seq ->
      assert_equal_list "cursor passes (tree_key, bound)" [ (199, 100) ]
        (to_seq seq |> List.of_seq);
      assert_equal_list "fold_seq passes (tree_key, bound)" [ (199, 100) ]
        (fold_seq (fun acc x -> x :: acc) [] seq))
    [ slice_seq ~from_:bound ~to_:bound ~cmp:asym_cmp set;
      rslice_seq ~from_:bound ~to_:bound ~cmp:asym_cmp set ];
  assert_equal_list "slice_seq passes (tree_key, bound)"
    [ (199, 100) ] (slice_seq ~from_:bound ~to_:bound ~cmp:asym_cmp set |> seq_to_list);
  assert_equal_list "rslice_seq passes (tree_key, bound)"
    [ (199, 100) ] (rslice_seq ~from_:bound ~to_:bound ~cmp:asym_cmp set |> seq_to_list)

let () =
  test_show_node_tree_string ();
  test_store_preserves_memory_tree_shape ();
  test_restored_add_uses_balanced_leaf_split ();
  test_storage_backed_pure_trees_do_not_rescan_before_edits ();
  test_of_list_by_bulk_builds_without_chained_updates ();
  test_to_list_materializes_tree_linearly ();
  test_settings_control_storage_branching_factor ();
  test_restore_preserves_settings_for_later_edits ();
  test_ref_type_controls_restored_node_cache ();
  test_reclaimable_ref_types_release_restored_nodes_after_gc ();
  test_strong_cache_eviction_reloads_nodes ();
  test_weak_cache_eviction_reloads_nodes ();
  test_settings_validate_branching_factor ();
  test_of_sorted_array_uses_sorted_input_and_settings ();
  test_sorted_order_and_uniqueness ();
  test_custom_comparator_and_uniqueness ();
  test_equal_comparator_slice_ranges ();
  test_restored_equal_comparator_slice_ranges ();
  test_pair_comparator_nil_wildcard_slices ();
  test_upstream_fractional_slice_boundaries ();
  test_slice_boundaries ();
  test_reverse_slice_boundaries ();
  test_seek ();
  test_slice_sequences_are_seekable_and_reversible ();
  test_fold_reduces_sets_and_sequences ();
  test_core__iter_over_transient ();
  test_upstream_stresstest_btset_parity ();
  test_upstream_stresstest_slice_parity ();
  test_upstream_stresstest_rslice_parity ();
  test_upstream_stresstest_seek_parity ();
  test_upstream_overflow_batched_insert_smoke ();
  test_storage_round_trip_and_stable_addresses ();
  test_stored_count_uses_cached_size ();
  test_restore_known_count_is_lazy_and_tracks_edits ();
  test_restore_known_count_empty_and_invalid ();
  test_restore_without_count_remains_compatible ();
  test_storage_uses_leaf_and_branch_nodes_for_large_sets ();
  test_storage_remove_preserves_unchanged_leaf_addresses ();
  test_remove_collapses_single_child_roots ();
  test_storage_remove_borrows_from_right_sibling ();
  test_nested_storage_remove_borrows_branch_from_right_sibling ();
  test_storage_add_preserves_unchanged_leaf_addresses ();
  test_restored_add_preserves_unchanged_leaf_addresses_lazily ();
  test_chained_restored_adds_keep_edit_path_without_rebuilding ();
  test_restored_remove_preserves_unchanged_leaf_addresses_lazily ();
  test_restored_mem_reads_only_needed_leaves ();
  test_restored_tree_refs_cache_repeated_access ();
  test_restored_mem_uses_binary_search_inside_stored_nodes ();
  test_restored_slice_reads_only_overlapping_leaves ();
  test_restored_reverse_slice_reads_only_overlapping_leaves ();
  test_restored_reverse_slice_avoids_branch_annotation_list ();
  test_restored_seq_seek_is_lazy ();
  test_restored_rseq_seek_is_lazy ();
  test_restored_slice_seq_construction_is_lazy ();
  test_restored_rslice_seq_construction_is_lazy ();
  test_storage_uses_nested_branch_nodes_for_very_large_sets ();
  test_storage_addresses_visit_stored_descendants ();
  test_nested_storage_remove_reuses_unchanged_branch_addresses ();
  test_restored_nested_remove_reuses_unchanged_branch_addresses_lazily ();
  test_restored_nested_add_reuses_unchanged_branch_addresses_lazily ();
  test_tree_slice_to_seq_seeks_lazily ();
  test_tree_slice_to_seq_does_not_recheck_bounds_per_value ();
  test_add_sorted_array_and_add_array ();
  test_seek_with_slice_comparator ();
  test_slice_asymmetric_bound_comparator ()
