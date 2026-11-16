open Ff
open Graph

let tricount (lst: (string * int * int) list) = 
  let table = Hashtbl.create (List.length lst) in
  let n = ref 2 in
  let graph = ref empty_graph in 
  graph := new_node !graph 0;
  graph := new_node !graph 1;
  List.iter (
    fun (name, _, _) -> (
      graph := new_node !graph !n;
      Hashtbl.add table name !n;
      for i=2 to !n do 
        graph := new_arc !graph { src=!n; tgt=i; lbl=max_int};
        graph := new_arc !graph { src=i; tgt=!n; lbl=max_int};
      done;
      n := !n+1
    )
  ) lst;
  List.iter (
    fun  (name, paid, received) -> 
      if received >= paid then graph := new_arc !graph { src=!n+1; tgt=(Hashtbl.find name); lbl=(received - paid)}
      else graph := new_arc !graph { src=(Hashtbl.find name); tgt=!n+2; lbl=(paid - received)}
  ) lst;
  (* Executes Ford Fulkerson's algorithm on user's inputs *)
  let residual_graph = ford_fulkerson graph !n+1 !n+2 in 
  (* Creates the final flow graph from the residual graph *)
  build_flow_graph graph residual_graph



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
  close_in infile;

  let infile = open_in path in
  let table = Hashtbl.create (approx_user_count)  
  
  (* Read all lines until end of file. *)
  let rec loop =
    try
      let line = input_line infile in

      (* Remove leading and trailing spaces. *)
      let line = String.trim line in
      if line = "" then loop
      else 
        try Scanf.sscanf line "%s %s %d" (
          fun spender receiver value -> 
            let paid, received = try Hashtbl.find spender with Not_found -> (0,0) in
            Hashtbl.add table spender (paid+value, received);
            let paid, received = try Hashtbl.find receiver with Not_found -> (0,0) in
            Hashtbl.add table receiver (paid, received+value)
        ); loop
        with e -> failwith "from_file"
    with End_of_file -> () (* Done *)
  in let final_lst = ... in
  
  close_in infile;
  final_lst