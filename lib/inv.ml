    open Core

    type item = {
        id       : string;
        name     : string;
        price    : float;
        category : string;
    } [@@deriving sexp, compare]

    type bin = {
        location              : string;
        mutable items         : item list;
        mutable capacity      : int;
        mutable current_stock : int;
    } [@@deriving sexp]

    type inventory_state = {
        mutable bins   : bin Int.Map.t;
        last_scan_time : Time_float.t ref;
    }

    let create_item ~id ~name ~price ~category = 
        { id; name; price; category }

    let create_bin ~location ~capacity =
        { location; items = []; capacity; current_stock = 0 }

    let init_inventory () : inventory_state =
        { bins = Int.Map.empty; last_scan_time = ref (Time_float.now ()) }

    let add_bin (state : inventory_state) (bin_id : int) (bin : bin) =
        state.bins <- Map.set state.bins ~key:bin_id ~data:bin

    let restock_bin (bin : bin) (item : item) (quantity : int) =
        if bin.current_stock + quantity > bin.capacity then
            failwith "Bin overflow";
        bin.items <- List.append bin.items (List.init quantity ~f:(fun _ -> item));
        bin.current_stock <- bin.current_stock + quantity

    let scan_bin (state : inventory_state) (bin_id : int) : (int * int) option =
        match Map.find state.bins bin_id with
        | None -> None
        | Some bin ->
            state.last_scan_time := Time_float.now ();
            Some (bin.current_stock, bin.capacity - bin.current_stock)

    let report_discrepancies (state : inventory_state) : string list =
        Map.fold state.bins ~init:[] ~f:(fun ~key:_ ~data:bin acc ->
            if bin.current_stock > bin.capacity then
                sprintf "Overstock in %s: %d extra" bin.location (bin.current_stock - bin.capacity) :: acc
            else if bin.current_stock <= (bin.capacity / 2) then
                sprintf "Low stock in %s: %d/%d" bin.location bin.current_stock bin.capacity :: acc
            else acc)
