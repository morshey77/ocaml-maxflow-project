open Ff
open Graph

let tricount (lst: (string * int * int) list) = 
  let table = Hashtbl.create (List.length lst) in
  let n = ref 2 in
  let graph = ref empty_graph in 

  graph := new_node !graph 0;
  graph := new_node !graph 1;

  List.iter
    (fun (name, paid, received) ->
      let id = !n in
      graph := new_node !graph id;
      Hashtbl.add table name id;
      incr n;
      if received > paid then
        graph := new_arc !graph { src = 0; tgt = id; lbl = received - paid }
      else if paid > received then
        graph := new_arc !graph { src = id; tgt = 1; lbl = paid - received })
    lst;

  let spenders, receivers = 
    List.fold_left (fun (sp_lst, re_lst) (name, paid, received) ->
      let id = Hashtbl.find table name in
        if received > paid then sp_lst, (id, received - paid) :: re_lst
        else if paid > received then (id, paid - received) :: sp_lst, re_lst
        else sp_lst, re_lst
    ) ([], []) lst in

  

  let residual_graph = ford_fulkerson !graph 0 1 in  
  build_flow_graph !graph residual_graph 

let tricount (lst: (string * int * int) list) = 
  let table = Hashtbl.create (List.length lst) in
  let n = ref 2 in
  let graph = ref empty_graph in 

  graph := new_node !graph 0;
  graph := new_node !graph 1;

  List.iter
    (fun (name, _, _) ->
      let id = !n in
      graph := new_node !graph id;
      Hashtbl.add table name id;
      for i = 2 to id - 1 do
        graph := new_arc !graph { src = id; tgt = i; lbl = max_int };
        graph := new_arc !graph { src = i; tgt = id; lbl = max_int }
      done;
      incr n)
    lst;

  List.iter
    (fun (name, paid, received) ->
      let id = Hashtbl.find table name in
      if received > paid then
        graph := new_arc !graph { src = 0; tgt = id; lbl = received - paid }
      else if paid > received then
        graph := new_arc !graph { src = id; tgt = 1; lbl = paid - received })
    lst;

  let residual_graph = ford_fulkerson !graph 0 1 in  
  build_flow_graph !graph residual_graph 

let from_file_tricount path =
  let infile = open_in path in

  (* Approx users by counting lines *)
  let rec count_loop count =
    try
      let line = input_line infile in
      count_loop (count + if line <> "" then 1 else 0)
    with End_of_file -> count
  in 
  let approx_user_count = 2 * (count_loop 0) in

  seek_in infile 0;

  let table = Hashtbl.create (approx_user_count) in
  
  (* Read all lines until end of file. *)
  let rec loop () =
    try
      (* Remove leading and trailing spaces. *)
      let line = String.trim (input_line infile) in 
      if line <> "" && line.[0] <> '#' then
        Scanf.sscanf line "%s %s %d" (
          fun spender receiver value -> 
            let paid, received = try Hashtbl.find table spender with Not_found -> (0,0) in
            Hashtbl.replace table spender (paid+value, received);
            let paid, received = try Hashtbl.find table receiver with Not_found -> (0,0) in
            Hashtbl.replace table receiver (paid, received+value)
        ); loop ()
    with End_of_file -> () (* Done *)
  in loop ();
  close_in infile;
  Hashtbl.fold (fun people (paid, received) lst -> (people, paid, received) :: lst) table []