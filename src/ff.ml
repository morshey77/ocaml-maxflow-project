open Graph
open Tools

(* 
  Returns either a path s->t where each label > 0 
  Or None
*)

(* Need to be change with a bfs *)
let find_path gr s t = 
  let rec dfs current visited =
    if current = t then Some (List.rev (current :: visited))
    else 
      List.find_map (fun {tgt; lbl; _} -> 
        if lbl > 0 && not (List.mem tgt visited) then 
          dfs tgt (current::visited)
        else None) (out_arcs gr current)
  in dfs s [] 

(* Finds the shortest path with bellman ford (cost is a matrix of edges with costs)*)
let find_path_with_cost gr costs s t =
  (* size of the graph *)
  let n = n_fold gr (fun acc _ -> acc + 1) 0 in

  (* init the algo *)
  let distance = Array.make n max_int in 
  let predecessor = Array.make n (-1) in 

  distance.(s) <- 0;

  (* Finds the shortests paths*)
  for _ = 2 to n do
  e_iter gr (
      fun arc -> 
      let new_dist = distance.(arc.src) + costs.(arc.src).(arc.tgt) in
      if new_dist < distance.(arc.tgt) then begin
        distance.(arc.tgt) <- new_dist;
        predecessor.(arc.tgt) <- arc.src;
      end 
    );
  done;
  
  (* Builds the path from s to t *)
  if distance.(t) = max_int then None 
  else  
    let rec nino acc id = 
      if id = s then s::acc
      else 
        nino (id::acc) predecessor.(id)
    in Some (nino [] t) 
  

(* Returns the capacity between vertecies u and v *)
let get_capacity gr u v = 
  match find_arc gr u v with 
  | None -> 0
  | Some arc -> arc.lbl

let rec sommets_to_arcs = function
	| u :: v :: rest -> (u, v) :: sommets_to_arcs (v :: rest)
	| _ -> []

(* Returns the bottleneck of a path *)
let find_min_capacity gr path = 
	List.fold_left (fun acc (u, v) -> min acc (get_capacity gr u v)) max_int (sommets_to_arcs path)
		
(* 
  Sets the flow along the path : 
    decrement from forward arc by min_capacity 
    increments the backward path by min_capacity 
*)
let update_graph gr path flow = 
	List.fold_left (fun acc (u, v) -> add_arc (add_arc acc u v (-flow)) v u flow) gr (sommets_to_arcs path)

(* 
  Implements the Ford Fulkerson algorithm
   - first parameter is the capacity graph
*)
let rec ford_fulkerson gr s p = 
	assert (s <> p);
  match find_path gr s p with 
  | None -> gr
  | Some path -> ford_fulkerson (update_graph gr path (find_min_capacity gr path)) s p

(* El fordo tio with costs u know *)
let ford_fulkerson_costs gr cost s p  = 
	assert (s <> p);
  e_iter gr (fun arc -> cost.(arc.tgt).(arc.src) <- -cost.(arc.src).(arc.tgt));
  let rec loop gr = 
    match find_path_with_cost gr cost s p with 
    | None -> gr
    | Some path -> loop (update_graph gr path (find_min_capacity gr path))
  in loop gr

(* 
  Returns the flow graph
*)
let build_flow_graph cap_graph res_graph =
  e_fold cap_graph (fun acc arc ->
    let res_cap = get_capacity res_graph arc.src arc.tgt in
    let flow = arc.lbl - res_cap in
    let lbl_str = "\"" ^ string_of_int flow ^ "/" ^ string_of_int arc.lbl ^ "\"" in
    new_arc acc { src = arc.src; tgt = arc.tgt; lbl = lbl_str }
  ) (clone_nodes cap_graph)

let build_expensive_flow_graph cap_graph res_graph cost =
  e_fold cap_graph (fun acc arc ->
    let res_cap = get_capacity res_graph arc.src arc.tgt in
    let flow = arc.lbl - res_cap in
    let lbl_str = "\"" ^ string_of_int cost.(arc.src).(arc.tgt) ^ " - " ^ string_of_int flow ^ "/" ^ string_of_int arc.lbl ^ "\"" in
    new_arc acc { src = arc.src; tgt = arc.tgt; lbl = lbl_str }
  ) (clone_nodes cap_graph)



