type 'a comparator = 'a -> 'a -> int
type ref_type = Strong | Weak
type settings = { branching_factor : int; ref_type : ref_type }
type 'a stored_node = Leaf of 'a array | Branch of 'a array * string array

type 'a storage = {
  store_node : ?address:string -> 'a stored_node -> string;
  restore_node : string -> 'a stored_node option;
  accessed : string -> unit;
}

module Node = struct
  type 'a t =
    | Ref of { max_key : 'a; address : string }
    | Leaf of {
        values : 'a array;
        len : int;
        address : string option;
        dirty : bool;
      }
    | Branch of {
        keys : 'a array;
        children : 'a t array;
        address : string option;
        dirty : bool;
      }
end

type 'a node = 'a Node.t
type 'a data = Empty | Tree of 'a node | Deferred of { address : string }

type 'a t = {
  cmp : 'a comparator;
  set_settings : settings;
  set_storage : 'a storage option;
  data : 'a data;
  count_cache : int option;
}

type direction = Asc | Desc

type 'a seq_source =
  | Seq_empty
  | Seq_tree of { storage : 'a storage option; root : 'a node }
  | Seq_deferred of { storage : 'a storage; address : string }

type 'a seq = {
  set_cmp : 'a comparator;
  slice_bounds : ('a comparator * 'a option * 'a option) option;
  direction : direction;
  source : 'a seq_source;
  lower : 'a option;
  upper : 'a option;
}

let normalize_cmp cmp left right =
  match cmp left right with n when n < 0 -> -1 | 0 -> 0 | _ -> 1

let default_cmp left right = Stdlib.compare left right
let default_settings = { branching_factor = 32; ref_type = Weak }

let validate_settings settings =
  if settings.branching_factor < 2 then
    invalid_arg "branching_factor must be at least 2";
  settings

let settings set = set.set_settings

let cache_storage settings storage =
  let restore_uncached address =
    storage.accessed address;
    storage.restore_node address
  in
  match settings.ref_type with
  | Strong ->
      (* Strong refs keep hot nodes resident, but an unbounded table would
         pin the whole index in memory on large graphs. Bound the cache with
         LRU eviction: storage is the source of truth, so evicted nodes are
         simply restored again on the next access. The tick scan on eviction
         is O(capacity) but runs only once per insert into a full cache. *)
      let max_nodes = 1024 in
      let cache = Hashtbl.create 128 in
      let tick = ref 0 in
      let insert address node =
        incr tick;
        if Hashtbl.length cache >= max_nodes && not (Hashtbl.mem cache address)
        then (
          let oldest_addr =
            Hashtbl.fold
              (fun addr (_, t) best ->
                match best with
                | None -> Some (addr, t)
                | Some (_, best_tick) ->
                    if t < best_tick then Some (addr, t) else best)
              cache None
          in
          (match oldest_addr with
           | Some (addr, _) -> Hashtbl.remove cache addr
           | None -> ()));
        Hashtbl.replace cache address (node, !tick)
      in
      {
        store_node =
          (fun ?address node ->
            let address = storage.store_node ?address node in
            insert address node;
            address);
        restore_node =
          (fun address ->
            match Hashtbl.find_opt cache address with
            | Some (node, _) ->
                incr tick;
                Hashtbl.replace cache address (node, !tick);
                Some node
            | None -> (
                match restore_uncached address with
                | Some node ->
                    insert address node;
                    Some node
                | None -> None));
        accessed = storage.accessed;
      }
  | Weak ->
      (* Weak slots do not pin node payloads, but the hash-table bindings
         themselves are strong. Bound them like the strong cache; otherwise
         every historical node address remains reachable forever. *)
      let max_nodes = 1024 in
      (* Evict a batch so the eviction-order scan is amortized across many
         inserts instead of running for every new address in a full cache. *)
      let eviction_batch = 256 in
      let cache = Hashtbl.create 128 in
      let tick = ref 0 in
      let insert address node =
        incr tick;
        if Hashtbl.length cache >= max_nodes && not (Hashtbl.mem cache address)
        then (
          let entries =
            Hashtbl.fold (fun addr (_, t) acc -> (t, addr) :: acc) cache []
            |> List.sort compare
          in
          let rec evict_batch n = function
            | [] -> ()
            | (_, addr) :: rest when n > 0 ->
                Hashtbl.remove cache addr;
                evict_batch (n - 1) rest
            | _ -> ()
          in
          evict_batch eviction_batch entries);
        let slot = Platform_weak_slot.create () in
        Platform_weak_slot.set slot node;
        Hashtbl.replace cache address (slot, !tick)
      in
      {
        store_node =
          (fun ?address node ->
            let address = storage.store_node ?address node in
            insert address node;
            address);
        restore_node =
          (fun address ->
            match Hashtbl.find_opt cache address with
            | Some (slot, _) -> (
                match Platform_weak_slot.get slot with
                | Some node ->
                    incr tick;
                    Hashtbl.replace cache address (slot, !tick);
                    Some node
                | None ->
                    Hashtbl.remove cache address;
                    (match restore_uncached address with
                     | Some node ->
                         insert address node;
                         Some node
                     | None -> None))
            | None -> (
                match restore_uncached address with
                | Some node ->
                    insert address node;
                    Some node
                | None -> None));
        accessed = storage.accessed;
      }

let empty_with_cmp ?storage settings cmp =
  let storage = Option.map (cache_storage settings) storage in
  {
    cmp;
    set_settings = settings;
    set_storage = storage;
    data = Empty;
    count_cache = Some 0;
  }

let empty_by ?(settings = default_settings) ?storage ?(cmp = default_cmp) () =
  let settings = validate_settings settings in
  empty_with_cmp ?storage settings (normalize_cmp cmp)

let empty () = empty_by ()

let chunks size values =
  let rec loop acc = function
    | [] -> List.rev acc
    | values ->
        let rec take count acc rest =
          if count = 0 then (List.rev acc, rest)
          else
            match rest with
            | [] -> (List.rev acc, [])
            | value :: rest -> take (count - 1) (value :: acc) rest
        in
        let chunk, rest = take size [] values in
        loop (chunk :: acc) rest
  in
  loop [] values

let prepend_array_prefix values len init =
  let acc = ref init in
  for i = len - 1 downto 0 do
    acc := values.(i) :: !acc
  done;
  !acc

let array_prefix_to_list values len = prepend_array_prefix values len []

let fold_array_prefix f init values len =
  let acc = ref init in
  for i = 0 to len - 1 do
    acc := f !acc values.(i)
  done;
  !acc

let storage_required = function
  | Some storage -> storage
  | None -> invalid_arg "storage-backed node requires storage"

let rec materialize_address_with storage address tail =
  match storage.restore_node address with
  | Some (Leaf values) -> prepend_array_prefix values (Array.length values) (tail ())
  | Some (Branch (_, child_addresses)) ->
      materialize_addresses_with storage child_addresses tail
  | None -> invalid_arg ("stored node not found: " ^ address)

and materialize_addresses_with storage addresses tail =
  let rec loop index =
    if index >= Array.length addresses then tail ()
    else
      materialize_address_with storage addresses.(index) (fun () ->
          loop (index + 1))
  in
  loop 0

let materialize_address storage address =
  materialize_address_with storage address (fun () -> [])

let rec materialize_node_into storage node acc =
  match node with
  | Node.Ref { address; _ } ->
      materialize_address_with (storage_required storage) address (fun () ->
          acc)
  | Node.Leaf { values; len; _ } -> prepend_array_prefix values len acc
  | Node.Branch { children; _ } ->
      let acc = ref acc in
      for i = Array.length children - 1 downto 0 do
        acc := materialize_node_into storage children.(i) !acc
      done;
      !acc

let materialize_node storage node = materialize_node_into storage node []

let materialize set =
  match set.data with
  | Empty -> []
  | Tree root -> materialize_node set.set_storage root
  | Deferred { address } ->
      materialize_address (storage_required set.set_storage) address

let root_node set =
  match set.data with Tree root -> Some root | Empty | Deferred _ -> None

let show_option_address = function None -> "none" | Some address -> address

let show_list show_value values =
  "[" ^ String.concat "; " (List.map show_value values) ^ "]"

let show_array show_value values = show_list show_value (Array.to_list values)

let show_node show_value root =
  let lines = ref [] in
  let add_line depth line =
    lines := (String.make (depth * 2) ' ' ^ line) :: !lines
  in
  let rec loop depth = function
    | Node.Ref { max_key; address } ->
        add_line depth
          (Printf.sprintf "Ref(address=%s max_key=%s)" address
             (show_value max_key))
    | Node.Leaf { values; len; address; _ } ->
        add_line depth
          (Printf.sprintf "Leaf(address=%s len=%d values=%s)"
             (show_option_address address)
             len
             (show_list show_value (array_prefix_to_list values len)))
    | Node.Branch { keys; children; address; _ } ->
        add_line depth
          (Printf.sprintf "Branch(address=%s keys=%s)"
             (show_option_address address)
             (show_array show_value keys));
        Array.iter (loop (depth + 1)) children
  in
  loop 0 root;
  String.concat "\n" (List.rev !lines)

let rec last = function
  | [] -> None
  | [ value ] -> Some value
  | _ :: rest -> last rest

let route_cmp order_cmp equality_cmp value key =
  match order_cmp value key with 0 -> equality_cmp value key | n -> n

let restore_stored_node storage address =
  match storage.restore_node address with
  | Some node -> node
  | None -> invalid_arg ("stored node not found: " ^ address)

let node_ref_key refs =
  match last refs with
  | Some (key, _) -> key
  | None -> invalid_arg "tree branch requires at least one child"

let node_branch_of_refs refs =
  let keys, children = List.split refs in
  Node.Branch
    {
      keys = Array.of_list keys;
      children = Array.of_list children;
      address = None;
      dirty = true;
    }

let rec node_of_refs settings = function
  | [] -> None
  | [ (_, node) ] -> Some node
  | refs ->
      refs
      |> chunks settings.branching_factor
      |> List.map (fun refs -> (node_ref_key refs, node_branch_of_refs refs))
      |> node_of_refs settings

let ceil_div_positive n divisor = 1 + ((n - 1) / divisor)

let data_of_distinct_sorted_array settings values len =
  if len = 0 then Empty
  else
    let bf = settings.branching_factor in
    let leaf_count = ceil_div_positive len bf in
    let keys = Array.make leaf_count values.(0) in
    let first_leaf =
      let first_len = min bf len in
      let arr = Array.sub values 0 first_len in
      Node.Leaf { values = arr; len = first_len; address = None; dirty = true }
    in
    let nodes = Array.make leaf_count first_leaf in
    keys.(0) <- values.(min bf len - 1);
    for chunk = 1 to leaf_count - 1 do
      let offset = chunk * bf in
      let chunk_len = min bf (len - offset) in
      let arr = Array.sub values offset chunk_len in
      keys.(chunk) <- arr.(chunk_len - 1);
      nodes.(chunk) <- Node.Leaf { values = arr; len = chunk_len; address = None; dirty = true }
    done;
    let rec build_level keys nodes =
      let n = Array.length nodes in
      if n = 1 then Tree nodes.(0)
      else
        let parent_count = ceil_div_positive n bf in
        let parent_keys = Array.make parent_count keys.(0) in
        let first_parent =
          let first_len = min bf n in
          let k = Array.sub keys 0 first_len in
          let c = Array.sub nodes 0 first_len in
          parent_keys.(0) <- k.(first_len - 1);
          Node.Branch { keys = k; children = c; address = None; dirty = true }
        in
        let parent_nodes = Array.make parent_count first_parent in
        for chunk = 1 to parent_count - 1 do
          let offset = chunk * bf in
          let chunk_len = min bf (n - offset) in
          let k = Array.sub keys offset chunk_len in
          let c = Array.sub nodes offset chunk_len in
          parent_keys.(chunk) <- k.(chunk_len - 1);
          parent_nodes.(chunk) <- Node.Branch { keys = k; children = c; address = None; dirty = true }
        done;
        build_level parent_keys parent_nodes
    in
    build_level keys nodes

type 'a tree_edit_result =
  | Tree_edit_unchanged
  | Tree_edit_empty
  | Tree_edit_one of 'a * 'a node
  | Tree_edit_two of 'a * 'a node * 'a * 'a node
  | Tree_edit_changed of ('a * 'a node) list

let array_insert_len values len index value =
  let result = Array.make (len + 1) value in
  Array.blit values 0 result 0 index;
  result.(index) <- value;
  Array.blit values index result (index + 1) (len - index);
  result

let array_remove_len values len index =
  if len = 1 then [||]
  else
    let first = if index = 0 then values.(1) else values.(0) in
    let result = Array.make (len - 1) first in
    Array.blit values 0 result 0 index;
    Array.blit values (index + 1) result index (len - index - 1);
    result

let array_split values =
  let length = Array.length values in
  let left_length = length / 2 in
  [
    Array.sub values 0 left_length;
    Array.sub values left_length (length - left_length);
  ]

(* cljs persistent-sorted-set keeps the previous storage address on a
   modified node and re-stores it in place: the first replacement node
   inherits [first_address], additional nodes get fresh addresses. *)
let tree_branch_refs_of_arrays ?first_address settings keys children =
  let length = Array.length keys in
  if length = 0 then []
  else if length <= settings.branching_factor then
    [
      ( keys.(length - 1),
        Node.Branch { keys; children; address = first_address; dirty = true } );
    ]
  else
    let key_chunks = array_split keys in
    let child_chunks = array_split children in
    List.mapi
      (fun index (keys, children) ->
        let address = if index = 0 then first_address else None in
        ( keys.(Array.length keys - 1),
          Node.Branch { keys; children; address; dirty = true } ))
      (List.combine key_chunks child_chunks)

let ref_arrays_of_list refs =
  let keys, children = List.split refs in
  (Array.of_list keys, Array.of_list children)

let branch_splice_one keys children index replacement =
  let length = Array.length keys in
  let replacement_keys, replacement_children = ref_arrays_of_list replacement in
  let replacement_length = Array.length replacement_keys in
  let result_length = length - 1 + replacement_length in
  if result_length = 0 then ([||], [||])
  else
    let first =
      if index > 0 then keys.(0)
      else if replacement_length > 0 then replacement_keys.(0)
      else keys.(1)
    in
    let first_child =
      if index > 0 then children.(0)
      else if replacement_length > 0 then replacement_children.(0)
      else children.(1)
    in
    let result_keys = Array.make result_length first in
    let result_children = Array.make result_length first_child in
    Array.blit keys 0 result_keys 0 index;
    Array.blit children 0 result_children 0 index;
    Array.blit replacement_keys 0 result_keys index replacement_length;
    Array.blit replacement_children 0 result_children index replacement_length;
    Array.blit keys (index + 1) result_keys
      (index + replacement_length)
      (length - index - 1);
    Array.blit children (index + 1) result_children
      (index + replacement_length)
      (length - index - 1);
    (result_keys, result_children)

let branch_replace_one settings ?address keys children index key child =
  let keys = Array.copy keys in
  let children = Array.copy children in
  keys.(index) <- key;
  children.(index) <- child;
  tree_branch_refs_of_arrays ?first_address:address settings keys children

let min_child_occupancy settings = ceil_div_positive settings.branching_factor 2

let array_append left right =
  let left_length = Array.length left in
  let right_length = Array.length right in
  if left_length = 0 then Array.copy right
  else if right_length = 0 then Array.copy left
  else
    let result = Array.make (left_length + right_length) left.(0) in
    Array.blit left 0 result 0 left_length;
    Array.blit right 0 result left_length right_length;
    result

let leaf_ref ?address values =
  if Array.length values = 0 then invalid_arg "leaf ref requires values";
  ( values.(Array.length values - 1),
    Node.Leaf { values; len = Array.length values; address; dirty = true } )

let branch_ref ?address keys children =
  let length = Array.length keys in
  if length = 0 then invalid_arg "branch ref requires keys";
  if length <> Array.length children then
    invalid_arg "branch keys and children arity mismatch";
  (keys.(length - 1), Node.Branch { keys; children; address; dirty = true })

let node_address = function
  | Node.Ref { address; _ } -> Some address
  | Node.Leaf { address; _ } | Node.Branch { address; _ } -> address

let total_cmp order_cmp equality_cmp left right =
  match order_cmp left right with 0 -> equality_cmp left right | n -> n

let find_insert_index_len_cmp cmp value values length =
  let rec loop low high =
    if low > high then `Insert low
    else
      let middle = (low + high) lsr 1 in
      let c = cmp values.(middle) value in
      if c < 0 then loop (middle + 1) high
      else if c > 0 then loop low (middle - 1)
      else `Found middle
  in
  loop 0 (length - 1)

let find_remove_index_len_cmp cmp value values length =
  let rec loop low high =
    if low > high then None
    else
      let middle = (low + high) lsr 1 in
      let c = cmp values.(middle) value in
      if c < 0 then loop (middle + 1) high
      else if c > 0 then loop low (middle - 1)
      else Some middle
  in
  loop 0 (length - 1)

let find_index_by_cmp_len cmp value values length =
  find_remove_index_len_cmp cmp value values length

let find_index_by_cmp cmp value values =
  find_index_by_cmp_len cmp value values (Array.length values)

let array_mem_by_cmp cmp value values =
  match find_index_by_cmp cmp value values with Some _ -> true | None -> false

let array_mem_by_cmp_len cmp value values len =
  match find_index_by_cmp_len cmp value values len with
  | Some _ -> true
  | None -> false

let find_child_index key_cmp value keys =
  let length = Array.length keys in
  if length = 0 then invalid_arg "tree branch cannot be empty";
  let low = ref 0 in
  let high = ref (length - 1) in
  let best = ref (-1) in
  while !low <= !high do
    let middle = (!low + !high) / 2 in
    let key = keys.(middle) in
    if key_cmp key value >= 0 then (
      best := middle;
      high := middle - 1)
    else low := middle + 1
  done;
  if !best < 0 then length - 1 else !best

let node_of_stored_branch keys child_addresses address =
  if Array.length keys <> Array.length child_addresses then
    invalid_arg "branch keys and addresses arity mismatch";
  let children =
    Array.mapi
      (fun index child_address ->
        let key = keys.(index) in
        Node.Ref { max_key = key; address = child_address })
      child_addresses
  in
  Node.Branch
    { keys = Array.copy keys; children; address = Some address; dirty = false }

let node_of_stored_node storage address =
  match restore_stored_node storage address with
  | Leaf values ->
      Node.Leaf
        {
          values;
          len = Array.length values;
          address = Some address;
          dirty = false;
        }
  | Branch (keys, child_addresses) ->
      node_of_stored_branch keys child_addresses address

let force_ref_node storage = function
  | Node.Ref { address; _ } -> node_of_stored_node storage address
  | node -> node

let node_leaf_values storage = function
  | Node.Leaf { values; len; _ } ->
      Some
        (if len = Array.length values then values else Array.sub values 0 len)
  | Node.Ref _ as node -> (
      match force_ref_node (storage_required storage) node with
      | Node.Leaf { values; len; _ } ->
          Some
            (if len = Array.length values then values
             else Array.sub values 0 len)
      | Node.Ref _ | Node.Branch _ -> None)
  | Node.Branch _ -> None

let node_branch_parts storage = function
  | Node.Branch { keys; children; _ } -> Some (keys, children)
  | Node.Ref _ as node -> (
      match force_ref_node (storage_required storage) node with
      | Node.Branch { keys; children; _ } -> Some (keys, children)
      | Node.Ref _ | Node.Leaf _ -> None)
  | Node.Leaf _ -> None

let branch_refs_of_arrays ?first_address settings keys children =
  tree_branch_refs_of_arrays ?first_address settings keys children

let branch_replace_range settings ?first_address keys children start
    remove_count replacements =
  let refs = ref [] in
  for index = Array.length children - 1 downto 0 do
    if index = start then refs := replacements @ !refs;
    if index < start || index >= start + remove_count then
      refs := (keys.(index), children.(index)) :: !refs
  done;
  let keys, children = ref_arrays_of_list !refs in
  branch_refs_of_arrays ?first_address settings keys children

let rebalance_leaf_child storage settings ?address keys children index child
    =
  match node_leaf_values storage child with
  | None -> None
  | Some values -> (
      let minimum = min_child_occupancy settings in
      if Array.length values >= minimum then None
      else
        let rebalance_with_right () =
          if index + 1 >= Array.length children then None
          else
            match node_leaf_values storage children.(index + 1) with
            | None -> None
            | Some right ->
                let combined_length =
                  Array.length values + Array.length right
                in
                if combined_length <= settings.branching_factor then
                  let merged = array_append values right in
                  Some
                    (branch_replace_range settings ?first_address:address keys
                       children index 2
                       [
                         leaf_ref
                           ?address:(node_address children.(index))
                           merged;
                       ])
                else
                  let needed = minimum - Array.length values in
                  if needed <= 0 || Array.length right - needed < minimum then
                    None
                  else
                    let borrowed = Array.sub right 0 needed in
                    let left = array_append values borrowed in
                    let right =
                      Array.sub right needed (Array.length right - needed)
                    in
                    Some
                      (branch_replace_range settings ?first_address:address
                         keys children index 2
                         [
                           leaf_ref
                             ?address:(node_address children.(index))
                             left;
                           leaf_ref
                             ?address:(node_address children.(index + 1))
                             right;
                         ])
        in
        let rebalance_with_left () =
          if index = 0 then None
          else
            match node_leaf_values storage children.(index - 1) with
            | None -> None
            | Some left ->
                let combined_length = Array.length left + Array.length values in
                if combined_length <= settings.branching_factor then
                  let merged = array_append left values in
                  Some
                    (branch_replace_range settings ?first_address:address keys
                       children
                       (index - 1)
                       2
                       [
                         leaf_ref
                           ?address:(node_address children.(index - 1))
                           merged;
                       ])
                else
                  let needed = minimum - Array.length values in
                  if needed <= 0 || Array.length left - needed < minimum then
                    None
                  else
                    let left_keep = Array.length left - needed in
                    let borrowed = Array.sub left left_keep needed in
                    let left = Array.sub left 0 left_keep in
                    let right = array_append borrowed values in
                    Some
                      (branch_replace_range settings ?first_address:address
                         keys children
                         (index - 1)
                         2
                         [
                           leaf_ref
                             ?address:(node_address children.(index - 1))
                             left;
                           leaf_ref
                             ?address:(node_address children.(index))
                             right;
                         ])
        in
        match rebalance_with_right () with
        | Some changed -> Some changed
        | None -> rebalance_with_left ())

let rebalance_branch_child storage settings ?address keys children index
    child =
  match node_branch_parts storage child with
  | None -> None
  | Some (child_keys, child_children) -> (
      let minimum = min_child_occupancy settings in
      if Array.length child_keys >= minimum then None
      else
        let rebalance_with_right () =
          if index + 1 >= Array.length children then None
          else
            match node_branch_parts storage children.(index + 1) with
            | None -> None
            | Some (right_keys, right_children) ->
                let combined_length =
                  Array.length child_keys + Array.length right_keys
                in
                if combined_length <= settings.branching_factor then
                  let merged_keys = array_append child_keys right_keys in
                  let merged_children =
                    array_append child_children right_children
                  in
                  Some
                    (branch_replace_range settings ?first_address:address keys
                       children index 2
                       [
                         branch_ref
                           ?address:(node_address children.(index))
                           merged_keys merged_children;
                       ])
                else
                  let needed = minimum - Array.length child_keys in
                  if needed <= 0 || Array.length right_keys - needed < minimum
                  then None
                  else
                    let borrowed_keys = Array.sub right_keys 0 needed in
                    let borrowed_children = Array.sub right_children 0 needed in
                    let left_keys = array_append child_keys borrowed_keys in
                    let left_children =
                      array_append child_children borrowed_children
                    in
                    let right_keys =
                      Array.sub right_keys needed
                        (Array.length right_keys - needed)
                    in
                    let right_children =
                      Array.sub right_children needed
                        (Array.length right_children - needed)
                    in
                    Some
                      (branch_replace_range settings ?first_address:address
                         keys children index 2
                         [
                           branch_ref
                             ?address:(node_address children.(index))
                             left_keys left_children;
                           branch_ref
                             ?address:(node_address children.(index + 1))
                             right_keys right_children;
                         ])
        in
        let rebalance_with_left () =
          if index = 0 then None
          else
            match node_branch_parts storage children.(index - 1) with
            | None -> None
            | Some (left_keys, left_children) ->
                let combined_length =
                  Array.length left_keys + Array.length child_keys
                in
                if combined_length <= settings.branching_factor then
                  let merged_keys = array_append left_keys child_keys in
                  let merged_children =
                    array_append left_children child_children
                  in
                  Some
                    (branch_replace_range settings ?first_address:address keys
                       children
                       (index - 1)
                       2
                       [
                         branch_ref
                           ?address:(node_address children.(index - 1))
                           merged_keys merged_children;
                       ])
                else
                  let needed = minimum - Array.length child_keys in
                  if needed <= 0 || Array.length left_keys - needed < minimum
                  then None
                  else
                    let left_keep = Array.length left_keys - needed in
                    let borrowed_keys = Array.sub left_keys left_keep needed in
                    let borrowed_children =
                      Array.sub left_children left_keep needed
                    in
                    let left_keys = Array.sub left_keys 0 left_keep in
                    let left_children = Array.sub left_children 0 left_keep in
                    let right_keys = array_append borrowed_keys child_keys in
                    let right_children =
                      array_append borrowed_children child_children
                    in
                    Some
                      (branch_replace_range settings ?first_address:address
                         keys children
                         (index - 1)
                         2
                         [
                           branch_ref
                             ?address:(node_address children.(index - 1))
                             left_keys left_children;
                           branch_ref
                             ?address:(node_address children.(index))
                             right_keys right_children;
                         ])
        in
        match rebalance_with_right () with
        | Some changed -> Some changed
        | None -> rebalance_with_left ())

let branch_replace_one_edit settings ?address keys children index key child =
  let len = Array.length keys in
  if len <= settings.branching_factor then (
    let keys =
      if key == keys.(index) then keys
      else (
        let copy = Array.copy keys in
        copy.(index) <- key;
        copy)
    in
    let children = Array.copy children in
    children.(index) <- child;
    Tree_edit_one
      (keys.(len - 1), Node.Branch { keys; children; address; dirty = true }))
  else
    Tree_edit_changed
      (branch_replace_one settings ?address keys children index key child)

let branch_splice_two settings ?address keys children index k1 c1 k2 c2 =
  let length = Array.length keys in
  let result_length = length + 1 in
  let result_keys = Array.make result_length k1 in
  let result_children = Array.make result_length c1 in
  Array.blit keys 0 result_keys 0 index;
  Array.blit children 0 result_children 0 index;
  result_keys.(index) <- k1;
  result_children.(index) <- c1;
  result_keys.(index + 1) <- k2;
  result_children.(index + 1) <- c2;
  Array.blit keys (index + 1) result_keys (index + 2) (length - index - 1);
  Array.blit children (index + 1) result_children (index + 2) (length - index - 1);
  if result_length <= settings.branching_factor then
    Tree_edit_one
      ( result_keys.(result_length - 1),
        Node.Branch
          {
            keys = result_keys;
            children = result_children;
            address;
            dirty = true;
          } )
  else
    let left_len = result_length / 2 in
    let right_len = result_length - left_len in
    let lk = Array.sub result_keys 0 left_len in
    let lc = Array.sub result_children 0 left_len in
    let rk = Array.sub result_keys left_len right_len in
    let rc = Array.sub result_children left_len right_len in
    Tree_edit_two
      ( lk.(left_len - 1),
        Node.Branch { keys = lk; children = lc; address; dirty = true },
        rk.(right_len - 1),
        Node.Branch { keys = rk; children = rc; address = None; dirty = true }
      )

let tree_edit_of_refs = function
  | [] -> Tree_edit_empty
  | [ (k, n) ] -> Tree_edit_one (k, n)
  | [ (k1, n1); (k2, n2) ] -> Tree_edit_two (k1, n1, k2, n2)
  | refs -> Tree_edit_changed refs

let rec add_to_address storage settings cmp value address =
  match restore_stored_node storage address with
  | Leaf values ->
      add_to_node (Some storage) settings cmp value
        (Node.Leaf
           {
             values;
             len = Array.length values;
             address = Some address;
             dirty = false;
           })
  | Branch (keys, child_addresses) ->
      add_to_node (Some storage) settings cmp value
        (node_of_stored_branch keys child_addresses address)

and add_to_node storage settings cmp value = function
  | Node.Ref _ as node ->
      add_to_node storage settings cmp value
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; address; _ } -> (
      match find_insert_index_len_cmp cmp value values len with
      | `Found _ -> Tree_edit_unchanged
      | `Insert index ->
          let inserted = array_insert_len values len index value in
          if len < settings.branching_factor then
            Tree_edit_one
              ( inserted.(len),
                Node.Leaf
                  { values = inserted; len = len + 1; address; dirty = true } )
          else
            let total = len + 1 in
            let left_len = total / 2 in
            let right_len = total - left_len in
            let left = Array.sub inserted 0 left_len in
            let right = Array.sub inserted left_len right_len in
            Tree_edit_two
              ( left.(left_len - 1),
                Node.Leaf { values = left; len = left_len; address; dirty = true },
                right.(right_len - 1),
                Node.Leaf
                  {
                    values = right;
                    len = right_len;
                    address = None;
                    dirty = true;
                  } ))
  | Node.Branch { keys; children; address; _ } -> (
      let index = find_child_index cmp value keys in
      match add_to_node storage settings cmp value children.(index) with
      | Tree_edit_unchanged -> Tree_edit_unchanged
      | Tree_edit_one (key, child) ->
          branch_replace_one_edit settings ?address keys children index key child
      | Tree_edit_two (k1, c1, k2, c2) ->
          branch_splice_two settings ?address keys children index k1 c1 k2 c2
      | Tree_edit_empty ->
          let keys, children = branch_splice_one keys children index [] in
          tree_edit_of_refs
            (branch_refs_of_arrays ?first_address:address settings keys children)
      | Tree_edit_changed changed ->
          let keys, children = branch_splice_one keys children index changed in
          tree_edit_of_refs
            (branch_refs_of_arrays ?first_address:address settings keys children))

let rec remove_from_address storage settings cmp value address =
  match restore_stored_node storage address with
  | Leaf values ->
      remove_from_node (Some storage) settings cmp value
        (Node.Leaf
           {
             values;
             len = Array.length values;
             address = Some address;
             dirty = false;
           })
  | Branch (keys, child_addresses) ->
      remove_from_node (Some storage) settings cmp value
        (node_of_stored_branch keys child_addresses address)

and remove_from_node storage settings cmp value = function
  | Node.Ref _ as node ->
      remove_from_node storage settings cmp value
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; address; _ } -> (
      match find_remove_index_len_cmp cmp value values len with
      | None -> Tree_edit_unchanged
      | Some index -> (
          array_remove_len values len index |> function
          | [||] -> Tree_edit_empty
          | values ->
              let new_len = Array.length values in
              Tree_edit_one
                ( values.(new_len - 1),
                  Node.Leaf { values; len = new_len; address; dirty = true } )))
  | Node.Branch { keys; children; address; _ } -> (
      let index = find_child_index cmp value keys in
      match remove_from_node storage settings cmp value children.(index) with
      | Tree_edit_unchanged -> Tree_edit_unchanged
      | Tree_edit_one (key, child) -> (
          match
            rebalance_leaf_child storage settings ?address keys children index
              child
          with
          | Some changed -> tree_edit_of_refs changed
          | None -> (
              match
                rebalance_branch_child storage settings ?address keys children
                  index child
              with
              | Some changed -> tree_edit_of_refs changed
              | None ->
                  branch_replace_one_edit settings ?address keys children index
                    key child))
      | Tree_edit_empty ->
          let keys, children = branch_splice_one keys children index [] in
          Tree_edit_changed
            (branch_refs_of_arrays ?first_address:address settings keys children)
      | Tree_edit_two (k1, c1, k2, c2) ->
          branch_splice_two settings ?address keys children index k1 c1 k2 c2
      | Tree_edit_changed changed ->
          let keys, children = branch_splice_one keys children index changed in
          Tree_edit_changed
            (branch_refs_of_arrays ?first_address:address settings keys children))

let data_of_tree_edit settings = function
  | Tree_edit_empty -> Empty
  | Tree_edit_one (_, root) -> Tree root
  | Tree_edit_two (k1, c1, k2, c2) ->
      Tree
        (Node.Branch
           {
             keys = [| k1; k2 |];
             children = [| c1; c2 |];
             address = None;
             dirty = true;
           })
  | Tree_edit_changed changed -> (
      match node_of_refs settings changed with
      | None -> Empty
      | Some root -> Tree root)
  | Tree_edit_unchanged -> invalid_arg "unexpected unchanged edit"

let add value set =
  let increment_count_cache set =
    {
      set with
      count_cache = Option.map (fun count -> count + 1) set.count_cache;
    }
  in
  match set.data with
  | Deferred { address } -> (
      let storage = storage_required set.set_storage in
      match add_to_address storage set.set_settings set.cmp value address with
      | Tree_edit_unchanged -> set
      | edit ->
          increment_count_cache
            { set with data = data_of_tree_edit set.set_settings edit })
  | Tree root -> (
      match
        add_to_node set.set_storage set.set_settings set.cmp value root
      with
      | Tree_edit_unchanged -> set
      | edit ->
          increment_count_cache
            { set with data = data_of_tree_edit set.set_settings edit })
  | Empty ->
      let values = [| value |] in
      {
        set with
        data =
          Tree
            (Node.Leaf { values; len = 1; address = None; dirty = true });
        count_cache = Some 1;
      }

let dedup_sorted_array cmp values =
  let n = Array.length values in
  if n <= 1 then (values, n)
  else
    let rec first_dup i =
      if i >= n then n
      else if cmp values.(i - 1) values.(i) = 0 then i
      else first_dup (i + 1)
    in
    let dup_at = first_dup 1 in
    if dup_at = n then (values, n)
    else
      let out = Array.make n values.(0) in
      Array.blit values 0 out 0 dup_at;
      let write = ref dup_at in
      for i = dup_at + 1 to n - 1 do
        let v = values.(i) in
        if cmp out.(!write - 1) v <> 0 then (
          out.(!write) <- v;
          incr write)
      done;
      (out, !write)

let split_even_leaf_refs ?first_address bf values total =
  let count = ceil_div_positive total bf in
  let base = total / count in
  let rem = total mod count in
  let refs = ref [] in
  let offset = ref total in
  for idx = count - 1 downto 0 do
    let chunk_len = if idx < rem then base + 1 else base in
    offset := !offset - chunk_len;
    let sub = Array.sub values !offset chunk_len in
    let address = if idx = 0 then first_address else None in
    refs :=
      ( sub.(chunk_len - 1),
        Node.Leaf { values = sub; len = chunk_len; address; dirty = true } )
      :: !refs
  done;
  !refs

let split_even_branch_refs ?first_address bf keys children total =
  let count = ceil_div_positive total bf in
  let base = total / count in
  let rem = total mod count in
  let refs = ref [] in
  let offset = ref total in
  for idx = count - 1 downto 0 do
    let chunk_len = if idx < rem then base + 1 else base in
    offset := !offset - chunk_len;
    let sub_k = Array.sub keys !offset chunk_len in
    let sub_c = Array.sub children !offset chunk_len in
    let address = if idx = 0 then first_address else None in
    refs :=
      ( sub_k.(chunk_len - 1),
        Node.Branch { keys = sub_k; children = sub_c; address; dirty = true } )
      :: !refs
  done;
  !refs

let merge_sorted_into_leaf cmp bf ?address leaf len values lo hi =
  let batch_len = hi - lo in
  let buf = Array.make (len + batch_len) values.(lo) in
  let i = ref 0 in
  let j = ref lo in
  let w = ref 0 in
  let added = ref 0 in
  while !i < len && !j < hi do
    let lv = leaf.(!i) in
    let rv = values.(!j) in
    let c = cmp lv rv in
    if c < 0 then (
      buf.(!w) <- lv;
      incr w;
      incr i)
    else if c > 0 then (
      buf.(!w) <- rv;
      incr w;
      incr added;
      incr j)
    else (
      buf.(!w) <- lv;
      incr w;
      incr i;
      incr j)
  done;
  if !i < len then (
    let rem = len - !i in
    Array.blit leaf !i buf !w rem;
    w := !w + rem);
  while !j < hi do
    buf.(!w) <- values.(!j);
    incr w;
    incr added;
    incr j
  done;
  let total = !w in
  if !added = 0 then (0, Tree_edit_unchanged)
  else if total <= bf then
    let arr = if total = Array.length buf then buf else Array.sub buf 0 total in
    ( !added,
      Tree_edit_one
        (arr.(total - 1), Node.Leaf { values = arr; len = total; address; dirty = true })
    )
  else
    (!added, Tree_edit_changed (split_even_leaf_refs ?first_address:address bf buf total))

let rec add_sorted_range_to_node storage settings cmp values lo hi = function
  | Node.Ref _ as node ->
      add_sorted_range_to_node storage settings cmp values lo hi
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values = leaf; len; address; _ } ->
      merge_sorted_into_leaf cmp settings.branching_factor ?address leaf len
        values lo hi
  | Node.Branch { keys; children; address; _ } ->
      let n = Array.length children in
      let first_idx = find_child_index cmp values.(lo) keys in
      let updates = ref [] in
      let total_added = ref 0 in
      let total_delta = ref 0 in
      let keys_changed = ref false in
      let pos = ref lo in
      let child_idx = ref first_idx in
      while !pos < hi do
        let idx = !child_idx in
        let sub_lo = !pos in
        let sub_hi =
          if idx = n - 1 then hi
          else
            let child_max = keys.(idx) in
            let p = ref sub_lo in
            while !p < hi && cmp values.(!p) child_max <= 0 do
              incr p
            done;
            !p
        in
        if sub_hi > sub_lo then (
          let added, edit =
            add_sorted_range_to_node storage settings cmp values sub_lo sub_hi
              children.(idx)
          in
          if added > 0 then (
            total_added := !total_added + added;
            match edit with
            | Tree_edit_unchanged -> ()
            | Tree_edit_one (k, c) ->
                if k != keys.(idx) then keys_changed := true;
                updates := (idx, [ (k, c) ]) :: !updates
            | Tree_edit_two (k1, c1, k2, c2) ->
                keys_changed := true;
                total_delta := !total_delta + 1;
                updates := (idx, [ (k1, c1); (k2, c2) ]) :: !updates
            | Tree_edit_changed refs ->
                keys_changed := true;
                total_delta := !total_delta + List.length refs - 1;
                updates := (idx, refs) :: !updates
            | Tree_edit_empty ->
                keys_changed := true;
                total_delta := !total_delta - 1;
                updates := (idx, []) :: !updates));
        pos := sub_hi;
        if !pos < hi then
          child_idx :=
            if idx + 1 < n && cmp values.(!pos) keys.(idx + 1) <= 0 then idx + 1
            else find_child_index cmp values.(!pos) keys
      done;
      if !total_added = 0 then (0, Tree_edit_unchanged)
      else if !total_delta = 0 && n <= settings.branching_factor then (
        let new_keys = if !keys_changed then Array.copy keys else keys in
        let new_children = Array.copy children in
        List.iter
          (fun (idx, refs) ->
            match refs with
            | [ (k, c) ] ->
                if !keys_changed then new_keys.(idx) <- k;
                new_children.(idx) <- c
            | _ -> invalid_arg "expected single replacement")
          !updates;
        ( !total_added,
          Tree_edit_one
            ( new_keys.(n - 1),
              Node.Branch
                {
                  keys = new_keys;
                  children = new_children;
                  address;
                  dirty = true;
                } ) ))
      else
        let new_len = n + !total_delta in
        let new_keys = Array.make new_len keys.(0) in
        let new_children = Array.make new_len children.(0) in
        let ordered = List.rev !updates in
        let src = ref 0 in
        let dst = ref 0 in
        List.iter
          (fun (idx, refs) ->
            let copy_len = idx - !src in
            if copy_len > 0 then (
              Array.blit keys !src new_keys !dst copy_len;
              Array.blit children !src new_children !dst copy_len;
              dst := !dst + copy_len);
            List.iter
              (fun (k, c) ->
                new_keys.(!dst) <- k;
                new_children.(!dst) <- c;
                incr dst)
              refs;
            src := idx + 1)
          ordered;
        let tail = n - !src in
        if tail > 0 then (
          Array.blit keys !src new_keys !dst tail;
          Array.blit children !src new_children !dst tail);
        if new_len <= settings.branching_factor then
          ( !total_added,
            Tree_edit_one
              ( new_keys.(new_len - 1),
                Node.Branch
                  {
                    keys = new_keys;
                    children = new_children;
                    address;
                    dirty = true;
                  } ) )
        else
          ( !total_added,
            Tree_edit_changed
              (split_even_branch_refs ?first_address:address
                 settings.branching_factor new_keys new_children new_len) )

let add_sorted_array values set =
  let raw_len = Array.length values in
  if raw_len = 0 then set
  else if raw_len = 1 then add values.(0) set
  else
    let distinct, len = dedup_sorted_array set.cmp values in
    if len = 0 then set
    else if len = 1 then add distinct.(0) set
    else
      match set.data with
      | Empty ->
          {
            set with
            data = data_of_distinct_sorted_array set.set_settings distinct len;
            count_cache = Some len;
          }
      | Deferred { address } -> (
          let storage = storage_required set.set_storage in
          let root = node_of_stored_node storage address in
          let added, edit =
            add_sorted_range_to_node set.set_storage set.set_settings set.cmp
              distinct 0 len root
          in
          if added = 0 then set
          else
            {
              set with
              data = data_of_tree_edit set.set_settings edit;
              count_cache = Option.map (fun c -> c + added) set.count_cache;
            })
      | Tree root ->
          let added, edit =
            add_sorted_range_to_node set.set_storage set.set_settings set.cmp
              distinct 0 len root
          in
          if added = 0 then set
          else
            {
              set with
              data = data_of_tree_edit set.set_settings edit;
              count_cache = Option.map (fun c -> c + added) set.count_cache;
            }

let add_array values set =
  let n = Array.length values in
  if n = 0 then set
  else if n = 1 then add values.(0) set
  else
    let copy = Array.copy values in
    Array.stable_sort set.cmp copy;
    add_sorted_array copy set

let of_list_by ?settings ?storage ?cmp values =
  let set = empty_by ?settings ?storage ?cmp () in
  let values = Array.of_list values in
  Array.stable_sort set.cmp values;
  let distinct, len = dedup_sorted_array set.cmp values in
  {
    set with
    data = data_of_distinct_sorted_array set.set_settings distinct len;
    count_cache = Some len;
  }

let of_list values = of_list_by values

let of_sorted_array_by ?settings ?storage ?cmp values =
  let set = empty_by ?settings ?storage ?cmp () in
  let distinct, len = dedup_sorted_array set.cmp values in
  {
    set with
    data = data_of_distinct_sorted_array set.set_settings distinct len;
    count_cache = Some len;
  }

let of_sorted_array values = of_sorted_array_by values

(* Only the root may lose a level. Keeping its sole child below it
   leaves that child without a sibling when the next removal rebalances. *)
let rec collapse_root = function
  | Tree (Node.Branch { children = [| child |]; _ }) -> collapse_root (Tree child)
  | data -> data

let remove_by ~cmp value set =
  let finish_remove set =
    {
      set with
      data = collapse_root set.data;
      count_cache = Option.map (fun count -> count - 1) set.count_cache;
    }
  in
  match set.data with
  | Deferred { address } -> (
      let storage = storage_required set.set_storage in
      match
        remove_from_address storage set.set_settings cmp value address
      with
      | Tree_edit_unchanged -> set
      | edit ->
          finish_remove
            { set with data = data_of_tree_edit set.set_settings edit })
  | Tree root -> (
      match
        remove_from_node set.set_storage set.set_settings cmp value root
      with
      | Tree_edit_unchanged -> set
      | edit ->
          finish_remove
            { set with data = data_of_tree_edit set.set_settings edit })
  | Empty -> set

let remove value set = remove_by ~cmp:set.cmp value set

type 'a invariant_info = {
  min_key : 'a option;
  max_key : 'a option;
  count : int option;
  height : int option;
}

let invariant_error message =
  invalid_arg ("persistent sorted set invariant violation: " ^ message)

let require_invariant condition message =
  if not condition then invariant_error message

let option_map2 f left right =
  match (left, right) with
  | Some left, Some right -> Some (f left right)
  | _ -> None

let validate_leaf_invariants cmp settings values len =
  require_invariant (len > 0) "leaf must not be empty";
  require_invariant
    (len <= Array.length values)
    "leaf len must not exceed array capacity";
  require_invariant
    (len <= settings.branching_factor)
    "leaf len must not exceed branching_factor";
  for index = 1 to len - 1 do
    require_invariant
      (cmp values.(index - 1) values.(index) < 0)
      "leaf values must be strictly sorted and unique"
  done;
  {
    min_key = Some values.(0);
    max_key = Some values.(len - 1);
    count = Some len;
    height = Some 0;
  }

let rec validate_node_invariants storage cmp settings is_root = function
  | Node.Ref { max_key; _ } ->
      require_invariant (Option.is_some storage)
        "stored ref requires storage on the set";
      { min_key = None; max_key = Some max_key; count = None; height = None }
  | Node.Leaf { values; len; _ } ->
      validate_leaf_invariants cmp settings values len
  | Node.Branch { keys; children; _ } ->
      validate_branch_invariants storage cmp settings is_root keys children

and validate_branch_invariants storage cmp settings is_root keys children =
  let length = Array.length keys in
  require_invariant (length > 0) "branch must not be empty";
  require_invariant
    (length = Array.length children)
    "branch key count must equal child count";
  require_invariant
    (length <= settings.branching_factor)
    "branch child count must not exceed branching_factor";
  require_invariant
    (is_root || length >= 1)
    "non-root branch must have at least one child";
  let total_count = ref (Some 0) in
  let expected_height = ref None in
  let first_min = ref None in
  let previous_max = ref None in
  for index = 0 to length - 1 do
    if index > 0 then
      require_invariant
        (cmp keys.(index - 1) keys.(index) < 0)
        "branch keys must be strictly sorted";
    let child_info =
      validate_node_invariants storage cmp settings false children.(index)
    in
    (match child_info.max_key with
    | Some max_key ->
        require_invariant
          (cmp keys.(index) max_key = 0)
          "branch key must equal child max key"
    | None -> invariant_error "child max key must be known");
    (match (!previous_max, child_info.min_key) with
    | Some previous_max, Some child_min ->
        require_invariant
          (cmp previous_max child_min < 0)
          "child ranges must be disjoint and ordered"
    | _ -> ());
    if index = 0 then first_min := child_info.min_key;
    previous_max := child_info.max_key;
    total_count := option_map2 ( + ) !total_count child_info.count;
    match (!expected_height, child_info.height) with
    | None, Some height -> expected_height := Some height
    | Some expected, Some height ->
        require_invariant (expected = height)
          "all children under a branch must have the same height"
    | _ -> ()
  done;
  {
    min_key = !first_min;
    max_key = Some keys.(length - 1);
    count = !total_count;
    height = Option.map (fun height -> height + 1) !expected_height;
  }

let validate_invariants set =
  match set.data with
  | Empty -> (
      match set.count_cache with
      | Some 0 | None -> ()
      | Some _ -> invariant_error "empty set count cache must be zero")
  | Deferred _ ->
      require_invariant
        (Option.is_some set.set_storage)
        "deferred set requires storage"
  | Tree root -> (
      let info =
        validate_node_invariants set.set_storage set.cmp set.set_settings true
          root
      in
      match set.count_cache with
      | Some expected -> (
          match info.count with
          | Some actual ->
              require_invariant (expected = actual)
                "count cache must match actual tree cardinality"
          | None -> ())
      | None -> ())

type search_step = Found | Stop | Continue

let rec search_deferred storage order_cmp equality_cmp value address =
  match storage.restore_node address with
  | Some (Leaf values) ->
      let cmp = total_cmp order_cmp equality_cmp in
      if array_mem_by_cmp cmp value values then Found
      else
        let length = Array.length values in
        if length > 0 && order_cmp value values.(length - 1) <= 0 then Stop
        else Continue
  | Some (Branch (keys, child_addresses)) -> (
      if Array.length keys <> Array.length child_addresses then
        invalid_arg "branch keys and addresses arity mismatch";
      let key_cmp = route_cmp order_cmp equality_cmp in
      let child_address =
        let length = Array.length keys in
        if length = 0 || key_cmp value keys.(length - 1) > 0 then None
        else Some child_addresses.(find_child_index key_cmp value keys)
      in
      match child_address with
      | Some child_address ->
          search_deferred storage order_cmp equality_cmp value child_address
      | None -> Continue)
  | None -> invalid_arg ("stored node not found: " ^ address)

let mem_in_deferred storage order_cmp equality_cmp value address =
  match search_deferred storage order_cmp equality_cmp value address with
  | Found -> true
  | Stop | Continue -> false

let rec search_node_by_cmp storage cmp value = function
  | Node.Ref _ as node ->
      search_node_by_cmp storage cmp value
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; _ } ->
      if array_mem_by_cmp_len cmp value values len then Found
      else if len > 0 && cmp value values.(len - 1) <= 0 then Stop
      else Continue
  | Node.Branch { keys; children; _ } ->
      let index = find_child_index cmp value keys in
      search_node_by_cmp storage cmp value children.(index)

let mem_in_node_by_cmp storage cmp value node =
  match search_node_by_cmp storage cmp value node with
  | Found -> true
  | Stop | Continue -> false

let mem value set =
  match set.data with
  | Empty -> false
  | Tree root -> mem_in_node_by_cmp set.set_storage set.cmp value root
  | Deferred { address } ->
      mem_in_deferred
        (storage_required set.set_storage)
        set.cmp set.cmp value address

let rec fold_address storage f init address =
  match storage.restore_node address with
  | Some (Leaf values) -> Array.fold_left f init values
  | Some (Branch (_, child_addresses)) ->
      Array.fold_left
        (fun acc child_address -> fold_address storage f acc child_address)
        init child_addresses
  | None -> invalid_arg ("stored node not found: " ^ address)

let rec fold_node storage f init = function
  | Node.Ref _ as node ->
      fold_node storage f init (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; _ } -> fold_array_prefix f init values len
  | Node.Branch { children; _ } ->
      Array.fold_left
        (fun acc child -> fold_node storage f acc child)
        init children

let known_count (set : 'a t) = set.count_cache

let count (set : 'a t) =
  match known_count set with
  | Some count -> count
  | None -> (
      match set.data with
      | Tree root -> fold_node set.set_storage (fun count _ -> count + 1) 0 root
      | Empty -> 0
      | Deferred { address } ->
          fold_address
            (storage_required set.set_storage)
            (fun count _ -> count + 1)
            0 address)

let to_list (set : 'a t) = materialize set

let fold f init set =
  match set.data with
  | Empty -> init
  | Tree root -> fold_node set.set_storage f init root
  | Deferred { address } ->
      fold_address (storage_required set.set_storage) f init address

let fold_list f init values = List.fold_left f init values

let lower_ok cmp from_ value =
  match from_ with None -> true | Some from_ -> cmp value from_ >= 0

let upper_ok cmp to_ value =
  match to_ with None -> true | Some to_ -> cmp value to_ <= 0

let child_before_range cmp from_ child_max =
  match from_ with None -> false | Some from_ -> cmp child_max from_ < 0

let child_after_range cmp to_ previous_child_max =
  match (to_, previous_child_max) with
  | Some to_, Some previous_child_max -> cmp previous_child_max to_ > 0
  | _ -> false

let slice_array_into_len cmp from_ to_ values len acc =
  let rec loop acc index =
    if index >= len then acc
    else
      let value = values.(index) in
      if not (lower_ok cmp from_ value) then loop acc (index + 1)
      else if not (upper_ok cmp to_ value) then acc
      else loop (value :: acc) (index + 1)
  in
  loop acc 0

let reverse_slice_array_into_len cmp from_ to_ values len acc =
  let rec loop acc index =
    if index < 0 then acc
    else
      let value = values.(index) in
      let in_range =
        match (from_, to_) with
        | None, None -> true
        | Some from_, None -> cmp value from_ <= 0
        | None, Some to_ -> cmp value to_ >= 0
        | Some from_, Some to_ -> cmp value from_ <= 0 && cmp value to_ >= 0
      in
      if in_range then loop (value :: acc) (index - 1)
      else
        match from_ with
        | Some from_ when cmp value from_ > 0 -> loop acc (index - 1)
        | _ -> acc
  in
  loop acc (len - 1)

let rec slice_deferred_into storage cmp from_ to_ address acc =
  match storage.restore_node address with
  | Some (Leaf values) ->
      slice_array_into_len cmp from_ to_ values (Array.length values) acc
  | Some (Branch (keys, child_addresses)) ->
      if Array.length keys <> Array.length child_addresses then
        invalid_arg "branch keys and addresses arity mismatch";
      let rec collect index previous_key acc =
        if index >= Array.length keys then acc
        else
          let key = keys.(index) in
          let child_address = child_addresses.(index) in
          if child_after_range cmp to_ previous_key then acc
          else if child_before_range cmp from_ key then
            collect (index + 1) (Some key) acc
          else
            collect (index + 1) (Some key)
              (slice_deferred_into storage cmp from_ to_ child_address acc)
      in
      collect 0 None acc
  | None -> invalid_arg ("stored node not found: " ^ address)

let slice_deferred storage cmp from_ to_ address =
  List.rev (slice_deferred_into storage cmp from_ to_ address [])

let rec reverse_slice_deferred_into storage cmp from_ to_ address acc =
  match storage.restore_node address with
  | Some (Leaf values) ->
      reverse_slice_array_into_len cmp from_ to_ values (Array.length values)
        acc
  | Some (Branch (keys, child_addresses)) ->
      if Array.length keys <> Array.length child_addresses then
        invalid_arg "branch keys and addresses arity mismatch";
      let rec collect index previous_key acc =
        if index >= Array.length keys then acc
        else
          let key = keys.(index) in
          let child_address = child_addresses.(index) in
          let acc = collect (index + 1) (Some key) acc in
          let child_above_range =
            match (from_, previous_key) with
            | Some from_, Some previous_key -> cmp previous_key from_ > 0
            | _ -> false
          in
          let child_below_range =
            match to_ with Some to_ -> cmp key to_ < 0 | None -> false
          in
          if child_above_range then acc
          else if child_below_range then acc
          else
            reverse_slice_deferred_into storage cmp from_ to_ child_address acc
      in
      collect 0 None acc
  | None -> invalid_arg ("stored node not found: " ^ address)

let reverse_slice_deferred storage cmp from_ to_ address =
  List.rev (reverse_slice_deferred_into storage cmp from_ to_ address [])

let first_index_for_lower cmp lower keys =
  match lower with
  | None -> Some 0
  | Some lower ->
      let length = Array.length keys in
      if length = 0 then None
      else if cmp keys.(length - 1) lower < 0 then None
      else Some (find_child_index cmp lower keys)

let first_child_index_strict key_cmp value keys =
  (* first index whose key is strictly greater than [value]; the last
     child when no key exceeds it. Descending cursors need this instead
     of [find_child_index]: with bound comparators that compare equal to
     a whole region (e.g. prefix bounds), the non-strict variant lands on
     the region's first subtree, while the correct descent starts at the
     subtree holding the region's end. *)
  let length = Array.length keys in
  if length = 0 then invalid_arg "tree branch cannot be empty";
  let low = ref 0 in
  let high = ref (length - 1) in
  let best = ref (-1) in
  while !low <= !high do
    let middle = (!low + !high) lsr 1 in
    let key = keys.(middle) in
    if key_cmp key value > 0 then (
      best := middle;
      high := middle - 1)
    else low := middle + 1
  done;
  if !best < 0 then length - 1 else !best

let first_index_for_upper cmp upper keys =
  match upper with
  | None -> if Array.length keys = 0 then None else Some (Array.length keys - 1)
  | Some upper ->
      let length = Array.length keys in
      if length = 0 then None else Some (first_child_index_strict cmp upper keys)

let lower_bound_index_len cmp lower values length =
  match lower with
  | None -> 0
  | Some lower ->
      if length = 0 || cmp values.(0) lower >= 0 then 0
      else
        let low = ref 1 in
        let high = ref (length - 1) in
        while !low <= !high do
          let middle = (!low + !high) lsr 1 in
          if cmp values.(middle) lower < 0 then low := middle + 1
          else high := middle - 1
        done;
        !low

let upper_bound_index_len cmp upper values length =
  match upper with
  | None -> length - 1
  | Some upper ->
      if length = 0 then -1
      else if cmp values.(length - 1) upper <= 0 then length - 1
      else
        let low = ref 0 in
        let high = ref (length - 2) in
        while !low <= !high do
          let middle = (!low + !high) lsr 1 in
          if cmp values.(middle) upper <= 0 then low := middle + 1
          else high := middle - 1
        done;
        !low - 1

let first_index_for_lower_int cmp from_ keys =
  match from_ with
  | None -> if Array.length keys = 0 then -1 else 0
  | Some lower ->
      let length = Array.length keys in
      if length = 0 || cmp keys.(length - 1) lower < 0 then -1
      else find_child_index cmp lower keys

let first_index_for_upper_int cmp upper keys =
  let length = Array.length keys in
  if length = 0 then -1
  else
    match upper with
    | None -> length - 1
    | Some upper -> first_child_index_strict cmp upper keys

let rec iter_range_node_asc storage cmp from_ to_ f = function
  | Node.Ref _ as node ->
      iter_range_node_asc storage cmp from_ to_ f
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; _ } ->
      let start = lower_bound_index_len cmp from_ values len in
      let stop = upper_bound_index_len cmp to_ values len in
      for i = start to stop do
        f values.(i)
      done
  | Node.Branch { keys; children; _ } ->
      let start_idx = first_index_for_lower_int cmp from_ keys in
      if start_idx >= 0 then (
        let n = Array.length children in
        let index = ref start_idx in
        let done_ = ref false in
        while !index < n && not !done_ do
          let idx = !index in
          let prev_gt_upper =
            if idx = 0 then false
            else
              match to_ with
              | Some upper -> cmp keys.(idx - 1) upper > 0
              | None -> false
          in
          if prev_gt_upper then done_ := true
          else (
            let child_from =
              if idx = start_idx then from_
              else
                match from_ with
                | Some lower when idx > 0 && cmp keys.(idx - 1) lower >= 0 -> None
                | _ -> from_
            in
            let child_to =
              match to_ with
              | Some upper when cmp keys.(idx) upper <= 0 -> None
              | _ -> to_
            in
            iter_range_node_asc storage cmp child_from child_to f children.(idx);
            incr index)
        done)

let rec fold_range_node_asc storage cmp from_ to_ f acc = function
  | Node.Ref _ as node ->
      fold_range_node_asc storage cmp from_ to_ f acc
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; _ } ->
      let start = lower_bound_index_len cmp from_ values len in
      let stop = upper_bound_index_len cmp to_ values len in
      let acc = ref acc in
      for i = start to stop do
        acc := f !acc values.(i)
      done;
      !acc
  | Node.Branch { keys; children; _ } ->
      let start_idx = first_index_for_lower_int cmp from_ keys in
      if start_idx < 0 then acc
      else (
        let n = Array.length children in
        let acc = ref acc in
        let index = ref start_idx in
        let done_ = ref false in
        while !index < n && not !done_ do
          let idx = !index in
          let prev_gt_upper =
            if idx = 0 then false
            else
              match to_ with
              | Some upper -> cmp keys.(idx - 1) upper > 0
              | None -> false
          in
          if prev_gt_upper then done_ := true
          else (
            let child_from =
              if idx = start_idx then from_
              else
                match from_ with
                | Some lower when idx > 0 && cmp keys.(idx - 1) lower >= 0 -> None
                | _ -> from_
            in
            let child_to =
              match to_ with
              | Some upper when cmp keys.(idx) upper <= 0 -> None
              | _ -> to_
            in
            acc :=
              fold_range_node_asc storage cmp child_from child_to f !acc
                children.(idx);
            incr index)
        done;
        !acc)

let rec fold_range_node_desc storage cmp lower upper f acc = function
  | Node.Ref _ as node ->
      fold_range_node_desc storage cmp lower upper f acc
        (force_ref_node (storage_required storage) node)
  | Node.Leaf { values; len; _ } ->
      let stop = upper_bound_index_len cmp upper values len in
      let start = lower_bound_index_len cmp lower values len in
      let acc = ref acc in
      for i = stop downto start do
        acc := f !acc values.(i)
      done;
      !acc
  | Node.Branch { keys; children; _ } ->
      let start_idx = first_index_for_upper_int cmp upper keys in
      if start_idx < 0 then acc
      else (
        let acc = ref acc in
        let index = ref start_idx in
        let done_ = ref false in
        while !index >= 0 && not !done_ do
          let idx = !index in
          let key = keys.(idx) in
          let below_lower =
            match lower with
            | Some lo -> cmp key lo < 0
            | None -> false
          in
          if below_lower then done_ := true
          else (
            let child_lower =
              match lower with
              | Some lo when idx > 0 && cmp keys.(idx - 1) lo >= 0 -> None
              | _ -> lower
            in
            let child_upper =
              match upper with
              | Some hi when cmp key hi <= 0 -> None
              | _ -> upper
            in
            acc :=
              fold_range_node_desc storage cmp child_lower child_upper f !acc
                children.(idx);
            decr index)
        done;
        !acc)

let slice_tree storage cmp from_ to_ root =
  List.rev
    (fold_range_node_asc storage cmp from_ to_
       (fun acc value -> value :: acc)
       [] root)

let reverse_slice_tree storage cmp from_ to_ root =
  List.rev
    (fold_range_node_desc storage cmp to_ from_
       (fun acc value -> value :: acc)
       [] root)

type 'a cursor_child = Cursor_node of 'a node | Cursor_address of string

type 'a cursor_children =
  | Cursor_nodes of 'a node array
  | Cursor_addresses of string array

type 'a cursor_frame = {
  keys : 'a array;
  children : 'a cursor_children;
  mutable index : int;
}

type 'a cursor = {
  storage : 'a storage option;
  cmp : 'a comparator;
  direction : direction;
  mutable lower : 'a option;
  upper : 'a option;
  root : 'a cursor_child;
  mutable initialized : bool;
  mutable stack : 'a cursor_frame list;
  mutable leaf : 'a array option;
  mutable leaf_len : int;
  mutable leaf_index : int;
}

let cursor_children_length = function
  | Cursor_nodes arr -> Array.length arr
  | Cursor_addresses arr -> Array.length arr

let cursor_children_get children index =
  match children with
  | Cursor_nodes arr -> Cursor_node arr.(index)
  | Cursor_addresses arr -> Cursor_address arr.(index)

let restore_cursor_child storage address =
  match storage.restore_node address with
  | Some (Leaf values) -> `Leaf (values, Array.length values)
  | Some (Branch (keys, child_addresses)) ->
      if Array.length keys <> Array.length child_addresses then
        invalid_arg "branch keys and addresses arity mismatch";
      `Branch (keys, Cursor_addresses child_addresses)
  | None -> invalid_arg ("stored node not found: " ^ address)

let rec read_cursor_child storage = function
  | Cursor_node (Node.Ref _ as node) ->
      read_cursor_child storage
        (Cursor_node (force_ref_node (storage_required storage) node))
  | Cursor_node (Node.Leaf { values; len; _ }) -> `Leaf (values, len)
  | Cursor_node (Node.Branch { keys; children; _ }) ->
      `Branch (keys, Cursor_nodes children)
  | Cursor_address address ->
      restore_cursor_child (storage_required storage) address

let set_cursor_leaf cursor values len =
  cursor.leaf <- Some values;
  cursor.leaf_index <-
    (match cursor.direction with
    | Asc ->
        cursor.leaf_len <-
          upper_bound_index_len cursor.cmp cursor.upper values len + 1;
        let index = lower_bound_index_len cursor.cmp cursor.lower values len in
        cursor.lower <- None;
        index
    | Desc ->
        cursor.leaf_len <- len;
        upper_bound_index_len cursor.cmp cursor.upper values len)

let push_cursor_branch cursor keys children =
  if Array.length keys <> cursor_children_length children then
    invalid_arg "branch keys and children arity mismatch";
  let index =
    match cursor.direction with
    | Asc -> first_index_for_lower cursor.cmp cursor.lower keys
    | Desc -> first_index_for_upper cursor.cmp cursor.upper keys
  in
  match index with
  | None -> ()
  | Some index -> cursor.stack <- { keys; children; index } :: cursor.stack

let rec load_cursor_child cursor child =
  match read_cursor_child cursor.storage child with
  | `Leaf (values, len) -> set_cursor_leaf cursor values len
  | `Branch (keys, children) ->
      push_cursor_branch cursor keys children;
      load_next_cursor_leaf cursor

and next_cursor_child cursor =
  match cursor.stack with
  | [] -> None
  | frame :: rest -> (
      match cursor.direction with
      | Asc ->
          if frame.index >= cursor_children_length frame.children then (
            cursor.stack <- rest;
            next_cursor_child cursor)
          else
            let previous_key =
              if frame.index = 0 then None
              else Some frame.keys.(frame.index - 1)
            in
            if child_after_range cursor.cmp cursor.upper previous_key then (
              cursor.stack <- [];
              None)
            else
              let child = cursor_children_get frame.children frame.index in
              frame.index <- frame.index + 1;
              Some child
      | Desc ->
          if frame.index < 0 then (
            cursor.stack <- rest;
            next_cursor_child cursor)
          else
            let key = frame.keys.(frame.index) in
            let child_below_range =
              match cursor.lower with
              | Some lower -> cursor.cmp key lower < 0
              | None -> false
            in
            if child_below_range then (
              cursor.stack <- [];
              None)
            else
              let child = cursor_children_get frame.children frame.index in
              frame.index <- frame.index - 1;
              Some child)

and load_next_cursor_leaf cursor =
  match next_cursor_child cursor with
  | None -> cursor.leaf <- None
  | Some child -> (
      load_cursor_child cursor child;
      match cursor.leaf with
      | Some _ when cursor.leaf_len = 0 -> load_next_cursor_leaf cursor
      | _ -> ())

let init_cursor cursor =
  if not cursor.initialized then (
    cursor.initialized <- true;
    load_cursor_child cursor cursor.root)

let stop_cursor cursor =
  cursor.stack <- [];
  cursor.leaf <- None

let cursor_seq storage cmp direction lower upper root =
  let cursor =
    {
      storage;
      cmp;
      direction;
      lower;
      upper;
      root;
      initialized = false;
      stack = [];
      leaf = None;
      leaf_len = 0;
      leaf_index = 0;
    }
  in
  let rec next_asc () =
    init_cursor cursor;
    match cursor.leaf with
    | None -> Seq.Nil
    | Some values ->
        if cursor.leaf_index >= cursor.leaf_len then (
          cursor.leaf <- None;
          load_next_cursor_leaf cursor;
          next_asc ())
        else
          let value = values.(cursor.leaf_index) in
          cursor.leaf_index <- cursor.leaf_index + 1;
          Seq.Cons (value, next_asc)
  in
  let rec next_desc () =
    init_cursor cursor;
    match cursor.leaf with
    | None -> Seq.Nil
    | Some values ->
        if cursor.leaf_index < 0 then (
          cursor.leaf <- None;
          load_next_cursor_leaf cursor;
          next_desc ())
        else
          let value = values.(cursor.leaf_index) in
          let above_upper =
            match cursor.upper with
            | Some upper -> cursor.cmp value upper > 0
            | None -> false
          in
          let below_lower =
            match cursor.lower with
            | Some lower -> cursor.cmp value lower < 0
            | None -> false
          in
          if above_upper then (
            cursor.leaf_index <- cursor.leaf_index - 1;
            next_desc ())
          else if below_lower then (
            stop_cursor cursor;
            Seq.Nil)
          else (
            cursor.leaf_index <- cursor.leaf_index - 1;
            Seq.Cons (value, next_desc))
  in
  match direction with Asc -> next_asc | Desc -> next_desc

let cursor_fold storage cmp direction lower upper root f init =
  let cursor =
    {
      storage;
      cmp;
      direction;
      lower;
      upper;
      root;
      initialized = false;
      stack = [];
      leaf = None;
      leaf_len = 0;
      leaf_index = 0;
    }
  in
  let rec loop acc =
    init_cursor cursor;
    match cursor.leaf with
    | None -> acc
    | Some values -> (
        match cursor.direction with
        | Asc ->
            if cursor.leaf_index >= cursor.leaf_len then (
              cursor.leaf <- None;
              load_next_cursor_leaf cursor;
              loop acc)
            else
              let value = values.(cursor.leaf_index) in
              cursor.leaf_index <- cursor.leaf_index + 1;
              loop (f acc value)
        | Desc ->
            if cursor.leaf_index < 0 then (
              cursor.leaf <- None;
              load_next_cursor_leaf cursor;
              loop acc)
            else
              let value = values.(cursor.leaf_index) in
              let above_upper =
                match cursor.upper with
                | Some upper -> cursor.cmp value upper > 0
                | None -> false
              in
              let below_lower =
                match cursor.lower with
                | Some lower -> cursor.cmp value lower < 0
                | None -> false
              in
              if above_upper then (
                cursor.leaf_index <- cursor.leaf_index - 1;
                loop acc)
              else if below_lower then (
                stop_cursor cursor;
                acc)
              else (
                cursor.leaf_index <- cursor.leaf_index - 1;
                loop (f acc value)))
  in
  loop init

let iter_range ?from_ ?to_ ?cmp f (set : 'a t) =
  let cmp = Option.value ~default:set.cmp cmp in
  match set.data with
  | Empty -> ()
  | Tree root -> iter_range_node_asc set.set_storage cmp from_ to_ f root
  | Deferred { address } ->
      let storage = storage_required set.set_storage in
      let root = node_of_stored_node storage address in
      iter_range_node_asc set.set_storage cmp from_ to_ f root

let fold_range ?from_ ?to_ ?cmp f init (set : 'a t) =
  let cmp = Option.value ~default:set.cmp cmp in
  match set.data with
  | Empty -> init
  | Tree root -> fold_range_node_asc set.set_storage cmp from_ to_ f init root
  | Deferred { address } ->
      let storage = storage_required set.set_storage in
      let root = node_of_stored_node storage address in
      fold_range_node_asc set.set_storage cmp from_ to_ f init root

let slice ?from_ ?to_ ?cmp (set : 'a t) =
  let cmp = Option.value ~default:set.cmp cmp in
  match set.data with
  | Empty -> []
  | Tree root -> slice_tree set.set_storage cmp from_ to_ root
  | Deferred { address } ->
      slice_deferred (storage_required set.set_storage) cmp from_ to_ address

let rslice ?from_ ?to_ ?cmp (set : 'a t) =
  let cmp = Option.value ~default:set.cmp cmp in
  match set.data with
  | Empty -> []
  | Tree root -> reverse_slice_tree set.set_storage cmp from_ to_ root
  | Deferred { address } ->
      reverse_slice_deferred
        (storage_required set.set_storage)
        cmp from_ to_ address

let seq_source_of_set set =
  match set.data with
  | Empty -> Seq_empty
  | Tree root -> Seq_tree { storage = set.set_storage; root }
  | Deferred { address } ->
      Seq_deferred { storage = storage_required set.set_storage; address }

let make_seq direction lower upper cmp (set : 'a t) =
  let source = seq_source_of_set set and set_cmp = set.cmp in
  match cmp with
  | None -> { set_cmp; source; direction; lower; upper; slice_bounds = None }
  | Some cmp ->
      { set_cmp; source; direction; lower = None; upper = None;
        slice_bounds = Some (cmp, lower, upper) }

let seq set = make_seq Asc None None None set
let rseq set = make_seq Desc None None None set

(* Slice bounds may be probes that only make sense on the right of the
   slice comparator. Seek keys use the set order. Intersect the two ranges
   on stored keys so seeking does not have to load the first leaf. *)
let scan_bounds seq =
  match seq.slice_bounds, seq.lower, seq.upper with
  | None, _, _ -> seq.set_cmp, seq.lower, seq.upper
  | Some bounds, None, None -> bounds
  | Some (cmp, from_, to_), lower, upper ->
      let compare_to_range value _ =
        if not (lower_ok cmp from_ value && lower_ok seq.set_cmp lower value) then -1
        else if not (upper_ok cmp to_ value && upper_ok seq.set_cmp upper value) then 1
        else 0
      in
      let bound a b = match a with Some _ -> a | None -> b in
      compare_to_range, bound lower from_, bound upper to_

let seq_to_list (seq : 'a seq) =
  let cmp, lower, upper = scan_bounds seq in
  match (seq.source, seq.direction) with
  | Seq_empty, (Asc | Desc) -> []
  | Seq_tree { storage; root }, Asc ->
      slice_tree storage cmp lower upper root
  | Seq_tree { storage; root }, Desc ->
      reverse_slice_tree storage cmp upper lower root
  | Seq_deferred { storage; address }, Asc ->
      slice_deferred storage cmp lower upper address
  | Seq_deferred { storage; address }, Desc ->
      reverse_slice_deferred storage cmp upper lower address

let to_seq (seq : 'a seq) =
  let cmp, lower, upper = scan_bounds seq in
  match (seq.source, seq.direction) with
  | Seq_empty, (Asc | Desc) -> Seq.empty
  | Seq_tree { storage; root }, Asc ->
      cursor_seq storage cmp Asc lower upper (Cursor_node root)
  | Seq_tree { storage; root }, Desc ->
      cursor_seq storage cmp Desc lower upper (Cursor_node root)
  | Seq_deferred { storage; address }, Asc ->
      cursor_seq (Some storage) cmp Asc lower upper
        (Cursor_address address)
  | Seq_deferred { storage; address }, Desc ->
      cursor_seq (Some storage) cmp Desc lower upper
        (Cursor_address address)

let seq_reverse (seq : 'a seq) =
  let direction = match seq.direction with Asc -> Desc | Desc -> Asc in
  { seq with direction }

let fold_seq f init (seq : 'a seq) =
  let cmp, lower, upper = scan_bounds seq in
  match (seq.source, seq.direction) with
  | Seq_empty, (Asc | Desc) -> init
  | Seq_tree { storage; root }, Asc ->
      fold_range_node_asc storage cmp lower upper f init root
  | Seq_tree { storage; root }, Desc ->
      fold_range_node_desc storage cmp lower upper f init root
  | Seq_deferred { storage; address }, Asc ->
      cursor_fold (Some storage) cmp Asc lower upper
        (Cursor_address address) f init
  | Seq_deferred { storage; address }, Desc ->
      cursor_fold (Some storage) cmp Desc lower upper
        (Cursor_address address) f init

let slice_seq ?from_ ?to_ ?cmp set = make_seq Asc from_ to_ cmp set
let rslice_seq ?from_ ?to_ ?cmp set = make_seq Desc to_ from_ cmp set

let max_bound cmp left right =
  match (left, right) with
  | None, bound | bound, None -> bound
  | Some left, Some right -> Some (if cmp left right >= 0 then left else right)

let min_bound cmp left right =
  match (left, right) with
  | None, bound | bound, None -> bound
  | Some left, Some right -> Some (if cmp left right <= 0 then left else right)

let seek key (seq : 'a seq) =
  let cmp = seq.set_cmp in
  let lower, upper =
    match seq.direction with
    | Asc -> (max_bound cmp seq.lower (Some key), seq.upper)
    | Desc -> (seq.lower, min_bound cmp seq.upper (Some key))
  in
  { seq with lower; upper }

let split_branch_refs refs =
  let keys, child_addresses = List.split refs in
  (Array.of_list keys, Array.of_list child_addresses)

let branch_key refs =
  match last refs with
  | Some (key, _) -> key
  | None -> invalid_arg "branch requires at least one child"

let store_branch ?address storage child_refs =
  let keys, child_addresses = split_branch_refs child_refs in
  storage.store_node ?address (Branch (keys, child_addresses))

let rec store_branch_tree ?address storage settings child_refs =
  if List.length child_refs <= settings.branching_factor then
    let address = store_branch ?address storage child_refs in
    (address, [ address ])
  else
    let child_groups = chunks settings.branching_factor child_refs in
    let branch_addresses =
      child_groups
      |> List.mapi (fun index child_group ->
          let address =
            store_branch
              ?address:(if index = 0 then address else None)
              storage child_group
          in
          (branch_key child_group, address))
    in
    let root, branch_tree_addresses =
      store_branch_tree storage settings branch_addresses
    in
    (root, branch_tree_addresses @ List.map snd branch_addresses)

let rec store_node_tree storage settings = function
  | Node.Ref { address; _ } -> (address, [ address ])
  | Node.Leaf { address = Some address; dirty = false; _ } ->
      (address, [ address ])
  | Node.Leaf { values; len; address; _ } ->
      let address =
        storage.store_node ?address (Leaf (Array.sub values 0 len))
      in
      (address, [ address ])
  | Node.Branch { address = Some address; dirty = false; _ } ->
      (address, [ address ])
  | Node.Branch { keys; children; address; _ } ->
      let child_refs = ref [] in
      let child_address_lists = ref [] in
      for index = 0 to Array.length children - 1 do
        let address, addresses =
          store_node_tree storage settings children.(index)
        in
        child_refs := (keys.(index), address) :: !child_refs;
        child_address_lists := addresses :: !child_address_lists
      done;
      let child_refs = List.rev !child_refs in
      let child_address_lists = List.rev !child_address_lists in
      let address, branch_addresses =
        store_branch_tree ?address storage settings child_refs
      in
      (address, branch_addresses @ List.concat child_address_lists)

let storage_of_set set =
  match (set.set_storage, set.data) with
  | Some storage, _ -> storage
  | None, Empty | None, Tree _ | None, Deferred _ ->
      invalid_arg "store requires a storage-backed set"

let store set =
  let storage = storage_of_set set in
  let stored_set address =
    { set with set_storage = Some storage; data = Deferred { address } }
  in
  match set.data with
  | Deferred { address } -> (address, set)
  | Tree root ->
      let address, _addresses = store_node_tree storage set.set_settings root in
      (address, stored_set address)
  | Empty ->
      let address = storage.store_node (Leaf [||]) in
      (address, stored_set address)

let restore ?count ?(cmp = default_cmp) ?(settings = default_settings) storage
    address =
  (match count with
  | Some count when count < 0 ->
      invalid_arg "restore count must be non-negative"
  | Some _ | None -> ());
  let settings = validate_settings settings in
  Some
    {
      cmp = normalize_cmp cmp;
      set_settings = settings;
      set_storage = Some (cache_storage settings storage);
      data = Deferred { address };
      count_cache = count;
    }
