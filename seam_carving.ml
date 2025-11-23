let charger_pgm fichier =
  let ic = open_in fichier in
  try
    let b = Buffer.create 10 in
    
    let rec lire_token () =
      try
        match input_char ic with
        | ' ' | '\n' | '\r' | '\t' -> 
            if Buffer.length b > 0 then (
              let res = Buffer.contents b in
              Buffer.clear b; 
              res 
            ) else lire_token ()
        | '#' -> 
            let rec sauter_ligne () =
              match input_char ic with '\n' -> lire_token () | _ -> sauter_ligne ()
            in sauter_ligne ()
        | c -> 
            Buffer.add_char b c; 
            lire_token ()
      with End_of_file ->
        if Buffer.length b > 0 then (
          let res = Buffer.contents b in
          Buffer.clear b;
          res
        ) else raise End_of_file
    in
    
    let header = lire_token () in
    if header <> "P2" then failwith "Format non supporté (doit être P2)";
    let width = int_of_string (lire_token ()) in
    let height = int_of_string (lire_token ()) in
    let _max_val = lire_token () in 
    
    Printf.printf "Image détectée : %d x %d pixels\n" width height;
    flush stdout; 

    let img = Array.make_matrix height width 0 in
    for i = 0 to height - 1 do
      for j = 0 to width - 1 do
        img.(i).(j) <- int_of_string (lire_token ())
      done;
    done;
    close_in ic;
    Printf.printf "Image chargée avec succès !\n";
    img
  with e -> 
    close_in ic; 
    Printf.printf "Erreur fatale pendant la lecture : %s\n" (Printexc.to_string e);
    failwith "Arrêt du programme"

let sauvegarder_pgm fichier img =
  let oc = open_out fichier in
  let h = Array.length img in
  let w = Array.length img.(0) in
  Printf.fprintf oc "P2\n%d %d\n255\n" w h;
  for i = 0 to h - 1 do
    for j = 0 to w - 1 do
      Printf.fprintf oc "%d " img.(i).(j)
    done;
    Printf.fprintf oc "\n"
  done;
  close_out oc;
  Printf.printf "Image sauvegardée sous : %s\n" fichier



let calculer_energie tt =
    let l = Array.length tt in
    let c = Array.length tt.(0) in
    let res = Array.make_matrix l c 0 in
    
   
    for i = 0 to l - 1 do
        for j = 0 to c - 1 do
            if i = 0 || i = l - 1 || j = 0 || j = c - 1 then 
                res.(i).(j) <- 1000000
            else
                res.(i).(j) <- abs (tt.(i+1).(j) - tt.(i-1).(j))
        done;
    done;
    res


let matrice_couts e =
    let l = Array.length e in
    let c = Array.length e.(0) in
    let m = Array.make_matrix l c 0 in
    
    m.(0) <- Array.copy e.(0);
    
    for i = 1 to l - 1 do 
        for j = 0 to c - 1 do
            let haut_gauche = if j > 0 then m.(i-1).(j-1) else max_int in
            let haut_milieu = m.(i-1).(j) in
            let haut_droite = if j < c - 1 then m.(i-1).(j+1) else max_int in
            
            m.(i).(j) <- e.(i).(j) + min haut_gauche (min haut_milieu haut_droite)
        done;
    done;
    m

let trouver_couture m =
    let l = Array.length m in
    let c = Array.length m.(0) in
    
    let min_index = ref 0 in
    let min_val = ref max_int in
    for j = 0 to c - 1 do
        if m.(l-1).(j) < !min_val then (
            min_val := m.(l-1).(j);
            min_index := j
        )
    done;
    
    let chemin = ref [!min_index] in 
    let j_actuel = ref !min_index in
    
    for i = l - 1 downto 1 do
        let j = !j_actuel in
        
        let val_g = if j > 0 then m.(i-1).(j-1) else max_int in
        let val_m = m.(i-1).(j) in
        let val_d = if j < c - 1 then m.(i-1).(j+1) else max_int in
        
        let m_val = min val_g (min val_m val_d) in
        
        if m_val = val_g then j_actuel := j - 1
        else if m_val = val_d then j_actuel := j + 1;
        
        chemin := !j_actuel :: !chemin
    done;
    !chemin 

let supprimer_couture tt couture_liste =
    let l = Array.length tt in
    let c = Array.length tt.(0) in
    let res = Array.make_matrix l (c - 1) 0 in
    
    let couture_array = Array.of_list couture_liste in
    
    for i = 0 to l - 1 do
        let col_a_supprimer = couture_array.(i) in
        let k = ref 0 in 
        
        for j = 0 to c - 1 do
            if j <> col_a_supprimer then (
                res.(i).(!k) <- tt.(i).(j);
                incr k 
            )
        done;
    done;
    res

let redimensionner m k =
    let img = ref m in
    for _ = 1 to k do
        let energie = calculer_energie !img in
        let couts = matrice_couts energie in
        let couture = trouver_couture couts in
        img := supprimer_couture !img couture
    done;
    !img
            



let () =

  let nom_entree = "entree.pgm" in
  let nom_sortie = "sortie.pgm" in
  
  if Sys.file_exists nom_entree then begin
    print_endline "Début du traitement...";
    let img = charger_pgm nom_entree in
    

    let pixels_a_enlever = 50 in (*nombre de pixels à supprimer par ligne*)
    let img_redim = redimensionner img pixels_a_enlever in
    
    sauvegarder_pgm nom_sortie img_redim;
    print_endline "Traitement terminé !"
  end else begin
    print_endline "Erreur : Le fichier 'entree.pgm' est introuvable."
  end
