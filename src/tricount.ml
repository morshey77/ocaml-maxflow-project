open Ff
open Graph

let tricount (lst: (string * int * int) list) = 
  (* Classer chaque profil en créditeur ou créancié *)
  let spenders, receivers = 
    List.fold_left (fun (sp_lst, re_lst) (name, paid, received) ->
      if received > paid then sp_lst, (name, received - paid) :: re_lst
      else if paid > received then (name, paid - received) :: sp_lst, re_lst
      else sp_lst, re_lst
    ) ([], []) lst in

  (* Classer par ordre de crédit / créance  *)
  let receivers_sort = List.sort (fun (_, a) (_, b) -> compare b a) receivers in 
  let spenders_sort = List.sort (fun (_, a) (_, b) -> compare b a) spenders in

  (* Créer le graph de base : source et puit *)
  let graph = new_node (new_node empty_graph 0) 1 in 

  (* Créer des arcs de solde et leur assigner des ids *)
  let gr, receivers_ids, next_id = List.fold_left
    (fun (g, acc, id) (name, debt) ->
      (new_arc (new_node g id) { src = 0; tgt = id; lbl = debt }, (id, name, debt)::acc, id+1)
    ) (graph, [], 2) receivers_sort in

  let gr, spenders_ids, _ = List.fold_left
    (fun (g, acc, id) (name, paid) ->
      (new_arc (new_node g id) { src = id; tgt = 1; lbl = paid }, (id, name, paid)::acc, id+1)
    ) (gr, [], next_id) spenders_sort in

  (* Ajouter les arrêtes *)
  let graph = List.fold_left (
    fun g (r_id, _, _) -> 
      List.fold_left (
        fun g (s_id, _, _) ->
          new_arc g { src = r_id; tgt = s_id; lbl = max_int }
      ) g spenders_ids
  ) gr receivers_ids in

  let residual_graph = ford_fulkerson graph 0 1 in  
  (build_flow_graph graph residual_graph, List.map (fun (id,name,_) -> (id,name)) (receivers_ids @ spenders_ids))

(* Lecture de la liste des dépenses *)
let tricount_from_file path =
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
  
  (* Lis toutes les lignes jusqu'à la fin du fichier *)
  let rec loop () =
    try
      (* Retire les espaces et lignes vides *)
      let line = String.trim (input_line infile) in 
      if line <> "" && line.[0] <> '#' then
        Scanf.sscanf line "%s a payé %d pour %s" (
          fun spender value receiver -> 
            let paid, received = try Hashtbl.find table spender with Not_found -> (0,0) in
            Hashtbl.replace table spender (paid+value, received);
            let paid, received = try Hashtbl.find table receiver with Not_found -> (0,0) in
            Hashtbl.replace table receiver (paid, received+value)
        ); loop ()
    with End_of_file -> () (* Done *)
  in loop ();
  close_in infile;
  Hashtbl.fold (fun people (paid, received) lst -> (people, paid, received) :: lst) table []


(* Fichier de sortie utilisateur *)
let tricount_to_file path (graph, names) =
  let outfile = open_out path in
  n_iter graph (fun node_id ->
    if node_id <> 0 && node_id <> 1 then
      List.iter (fun arc ->
        if arc.tgt <> 1 then begin
          let value = Scanf.sscanf arc.lbl "\"%d/%d\"" (fun n1 _ -> n1) in
          if value > 0 then
            Printf.fprintf outfile "%s doit rembourser %d à %s\n"
              (List.assoc node_id names) value (List.assoc arc.tgt names)
        end
      ) (out_arcs graph node_id)
  );
  close_out outfile


(* TODO : return comme l'entrée ; afichages liste de dépenses *) 