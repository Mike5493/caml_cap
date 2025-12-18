open Core
open Caml_cap

let () =
  let state = Inv.init_inventory () in

  (* Create some items *)
  let widget = Inv.create_item ~id:"001" ~name:"Widget" ~price:9.99 ~category:"Electronics" in
  let gadget = Inv.create_item ~id:"002" ~name:"Gadget" ~price:4.99 ~category:"Tools" in

  (* Create and add bins *)
  let bin1 = Inv.create_bin ~location:"Aisle 1, Shelf A" ~capacity:100 in
  let bin2 = Inv.create_bin ~location:"Aisle 2, Shelf B" ~capacity:200 in

  Inv.add_bin state 1 bin1;
  Inv.add_bin state 2 bin2;

  (* Restock *)
  Inv.restock_bin bin1 widget 50;
  Inv.restock_bin bin2 gadget 180;

  (* Perform Scan *)
  begin match Inv.scan_bin state 1 with
  | None -> printf "Bin 1 not found\n"
  | Some (stock, space) ->
      printf "Scan Bin 1: %d in stock, %d space left\n" stock space
  end;

  (* Time output *)
  printf "Last scan: %s\n" (Time_float.to_string_utc ! (state.last_scan_time));

  (* Discrepancy repott *)
  let discrepancies = Inv.report_discrepancies state in
  if not (List.is_empty discrepancies) then begin
    print_endline "\n======= Discrepancy Report =======";
    List.iter discrepancies ~f:print_endline
  end
