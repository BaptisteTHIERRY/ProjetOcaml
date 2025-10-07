(* ----- Projet Labyrinthe ----- *)
(* @authors:
   THIERRY Baptiste
   GARNIER Quentin 
*)

#directory "+threads";; 
#load "graphics.cma";;
#load "unix.cma";;
#load "threads.cma";;
Random.self_init ();;


(* Constantes et variables globales *)

let taille_case = 50;;
let l = ref 10;; (* l -> [6;32] *)
let h = ref 10;; (* h -> [6;16] *)
let width = ref (taille_case * (!l + 1));;
let height = ref (taille_case * (!h + 1));;
let upleftx = 10;;
let uplefty = ref (!height - 10);;

let case_pacman = ref 0;;
let case_fantome = ref (!l - 1);;
let fin = ref 0;;
let ingame = ref 0;;
let loop = ref 1;;

let couleur_fond = Graphics.rgb 0 0 0 (* noir *);;
let couleur_mur = Graphics.rgb 150 150 150 (* gris *);;



(* Module UF *)

module UnionFind = struct
  type cellule = {mutable parent: int; mutable rang: int} (* Pas de type abstrait *)

  (* Creer/Initialise une case d'une structure de type uf*)
  let creerCellule x = {parent = x; rang = 0}

  let rec find uf p =
    (* Voir pseudo code wikipedia *)
    if (uf.(p)).parent = p then p
    else ( (uf.(p)).parent <- (find uf (uf.(p)).parent); (uf.(p)).parent )

  let union uf n m =
    (* Voir pseudo code wikipedia *)
    let nRacine = uf.(find uf n) in
    let mRacine = uf.(find uf m) in
      if nRacine.parent <> mRacine.parent then
        if (nRacine.rang < mRacine.rang) then 
          nRacine.parent <- mRacine.parent
        else
          (mRacine.parent <- nRacine.parent;
           if (nRacine.rang = mRacine.rang) then nRacine.rang <- nRacine.rang + 1;)

  let create n = 
    (* Creer/Initialise une structure de type uf *)
    let t = Array.make n (creerCellule 0) in
      for i = 1 to (n-1) do
        t.(i) <- (creerCellule i)
      done;
      t
end



(* Generation du labyrinthe *)

let mur_au_hasard () = (* renvoie un triplet (d, x, y) *)
  let n = Random.int ((!l-1) * !h + !l * (!h-1)) in
    if n < (!l-1) * !h then (0, n mod (!l-1), n / (!l-1))
    else 
      let n2 = n - (!l-1) * !h in
        (1, n2 mod !l, n2 / !l)


let initialisationMurPresent () =
  let tab = Array.make 2 [||] in
    for i=0 to 1 do
      let largeur1 = Array.make (!l) [||] in
        tab.(i) <- largeur1
    done;
    for i=0 to (!l - 1) do
      let ligne1 = Array.make !h true in
      let ligne2 = Array.make !h true in
        tab.(0).(i) <- ligne1;
        tab.(1).(i) <- ligne2
    done;
    tab


let case_adjacentes (d,x,y) = 
  let case = y * !l + x in (* numero de la case *)
    match d with
      | 0 when x+1 < !l -> (case, case + 1) (* si elle n'est pas tout a droite *)
      | 1 when y+1 < !h -> (case, case + !l) (* si elle n'est pas tout en bas *)
      | _ -> (case, case) (* pour traiter tous les cas et ne pas creer d'exception/erreur *)


let generate_lab () =
  (* Voir pseudo code dans le sujet du projet *)
  let mur_present = initialisationMurPresent () in
  let uf = UnionFind.create (!l * !h) in
  let i = ref 1 in
    while !i < (!l * !h)  do (* Petite nuance par rapport au pseudo code du sujet *)
      let m = mur_au_hasard () in
      let (c1, c2) = case_adjacentes m in
        if c2 <> c1 then
          if UnionFind.find uf c1 = UnionFind.find uf c2 then i := !i
          else 
            (UnionFind.union uf c1 c2;
             let (d,x,y) = m in
               mur_present.(d).(x).(y) <- false;
               i := !i + 1)
    done;
    mur_present;;



(* Dessin du labyrinthe *)

let trace_pourtour () =
  Graphics.moveto upleftx !uplefty; (* point en haut gauche *)
  Graphics.lineto (taille_case * !l + upleftx) !uplefty; (* point en haut droite *)
  Graphics.lineto (upleftx + taille_case * !l) (!uplefty - (taille_case * (!h-1))); 
  Graphics.moveto (upleftx + taille_case * !l) (!uplefty - (taille_case * !h)); (* point en bas droite *)
  Graphics.lineto upleftx (!uplefty - ( taille_case * !h)); (* point en bas gauche *)
  Graphics.lineto upleftx !uplefty (* retour point haut gauche *)


let trace_mur (d,x,y) = match d with
  | 0 -> 
      let x1 = (upleftx + (x+1)*taille_case) in
      let y1 = (!uplefty - y*taille_case) in
        Graphics.moveto x1 y1;
        Graphics.lineto x1 (y1 - taille_case)
  | 1 -> 
      let x2 = (upleftx + x*taille_case) in
      let y2 = (!uplefty - (y+1) * taille_case) in
        Graphics.moveto x2 y2;
        Graphics.lineto (x2 + taille_case) y2
  | _ -> assert false


let open_window =
  (let size = (" "^string_of_int !width ^ "x" ^ string_of_int !height) in
     Graphics.open_graph size;
     Graphics.set_window_title "Projet THIERRY - GARNIER";)


let trace_lab mur_present =
  (
    Graphics.set_color couleur_fond;
    Graphics.fill_rect 0 0 (Graphics.size_x ()) (Graphics.size_y ());
    Graphics.set_color couleur_mur;
    trace_pourtour ();
    for t=0 to 1 do
      for i=0 to (!l-1) do
        for j=0 to (!h-1) do 
          if mur_present.(t).(i).(j) && not (t = 0 && i = (!l-1) && j = (!h-1))  then trace_mur (t,i,j)
        done;
      done;
    done;
  )



(* Fonctions diverses *)

let update_values la ha pm = 
  l := la;
  h := ha;
  width := (taille_case * (la + 1));
  height := (taille_case * (ha + 1));
  uplefty := !height - 10;
  case_fantome := (la - 1)


let start () = 
  case_pacman := 0;
  case_fantome := (!l - 1);
  fin := 0;
  (* On ferme le graph avant de le rouvrir, afin d'actualiser la taille du graph pour le labyrinthe *)
  Graphics.close_graph();
  Graphics.open_graph (" "^string_of_int !width ^ "x" ^ string_of_int !height);
  ingame :=  1


let end_game () =
  Graphics.close_graph ();
  loop := 0;
  fin := 2


(* Ce menu sert en cas d'erreur de lecture de la police *)
(* Le menu standard voit toutes ses valeurs de moveto differentes du custom pour un affichage plus esthetique malgre la police (et taille du texte) de base *)
let standard_menu () = 
  (
    let wid = Graphics.size_x () in
    let hei = Graphics.size_y () in
    let white =  (Graphics.rgb 255 255 255) in
      Graphics.set_color couleur_fond;
      Graphics.fill_rect 0 0 wid hei;
      Graphics.set_color (Graphics.rgb 50 200 240);
      Graphics.moveto (wid/2 - 40) (4*hei/5);
      Graphics.set_font "fixed"; (* police par defaut *)
      Graphics.draw_string "Pacman OCaml";
      Graphics.set_color white;
      Graphics.moveto (wid/2 - 115) (4*hei/5 - 40);
      Graphics.draw_string "Par Baptiste Thierry et Quentin Garnier";

      Graphics.moveto (wid/2 - 60) (hei/2);
      Graphics.draw_string ("Longueur : "^string_of_int !l^" cases");
      Graphics.moveto (wid/2 - 55) (hei/2 - 30);
      Graphics.draw_string ("Hauteur : "^string_of_int !h^" cases");

      Graphics.set_color (Graphics.rgb 240 50 50);
      Graphics.moveto (wid/2 - 140) (hei/2 + 30);
      Graphics.draw_string "-";
      Graphics.moveto (wid/2 - 150) (hei/2);
      Graphics.draw_string "[O]";
      Graphics.moveto (wid/2 - 150) (hei/2 - 30);
      Graphics.draw_string "[L]";

      Graphics.set_color (Graphics.rgb 50 240 50);
      Graphics.moveto (wid/2 + 130) (hei/2 + 30);
      Graphics.draw_string "+";
      Graphics.moveto (wid/2 + 120) (hei/2);
      Graphics.draw_string "[P]";
      Graphics.moveto (wid/2 + 120) (hei/2 - 30);
      Graphics.draw_string "[M]";

      Graphics.set_color white;
      Graphics.moveto (wid/2 - 62) 104;
      Graphics.draw_string "Z Q S D pour avancer";
      Graphics.moveto (wid/2 - 87) 80;
      Graphics.draw_string "Appuyez sur [C] pour quitter";
      Graphics.moveto (wid/2 - 94) 40;
      Graphics.set_color (Graphics.rgb 50 240 50);
      Graphics.draw_string "Appuyez sur [K] pour commencer";
      Graphics.set_color white;
  )


(* Menu avec police stylisee et taille variable (plus agreable a lire) *)
let custom_menu () = 
  (
    let wid = Graphics.size_x () in
    let hei = Graphics.size_y () in
    let white =  (Graphics.rgb 255 255 255) in
      Graphics.set_color couleur_fond;
      Graphics.fill_rect 0 0 wid hei;
      Graphics.set_color (Graphics.rgb 50 200 240);
      Graphics.moveto (wid/2 - 170) (4*hei/5);
      Graphics.set_font "-*-fixed-medium-r-semicondensed--60-*-*-*-*-*-iso8859-1"; (* Change la police et la taille de la police en 60 *)
      Graphics.draw_string "Pacman OCaml";
      Graphics.set_color white;
      Graphics.set_font "-*-fixed-medium-r-semicondensed--16-*-*-*-*-*-iso8859-1";
      Graphics.moveto (wid/2 - 158) (4*hei/5 - 40);
      Graphics.draw_string "Par Baptiste Thierry et Quentin Garnier";

      Graphics.set_font "-*-fixed-medium-r-semicondensed--20-*-*-*-*-*-iso8859-1";
      Graphics.moveto (wid/2 - 100) (hei/2);
      Graphics.draw_string ("Longueur : "^string_of_int !l^" cases");
      Graphics.moveto (wid/2 - 95) (hei/2 - 30);
      Graphics.draw_string ("Hauteur : "^string_of_int !h^" cases");

      Graphics.set_color (Graphics.rgb 240 50 50);
      Graphics.moveto (wid/2 - 140) (hei/2 + 30);
      Graphics.draw_string "-";
      Graphics.moveto (wid/2 - 150) (hei/2);
      Graphics.draw_string "[O]";
      Graphics.moveto (wid/2 - 150) (hei/2 - 30);
      Graphics.draw_string "[L]";

      Graphics.set_color (Graphics.rgb 50 240 50);
      Graphics.moveto (wid/2 + 130) (hei/2 + 30);
      Graphics.draw_string "+";
      Graphics.moveto (wid/2 + 120) (hei/2);
      Graphics.draw_string "[P]";
      Graphics.moveto (wid/2 + 120) (hei/2 - 30);
      Graphics.draw_string "[M]";

      Graphics.set_color white;
      Graphics.moveto (wid/2 - 100) 104;
      Graphics.draw_string "Z Q S D pour avancer";
      Graphics.moveto (wid/2 - 136) 80;
      Graphics.draw_string "Appuyez sur [C] pour quitter";
      Graphics.moveto (wid/2 - 145) 40;
      Graphics.set_color (Graphics.rgb 50 240 50);
      Graphics.draw_string "Appuyez sur [K] pour commencer";
      Graphics.set_color white;
      Graphics.set_font "fixed"; (* police par defaut *)
  )


(* Affiche le menu avec gestion d'erreur de lecture de la police *)
let rec menu () =
  (
    (try
       custom_menu ()
     with
       | _ -> standard_menu ());

    while !ingame = 0 do
      let touche = Graphics.read_key () in
        match touche with
          | 'o' ->  if !l > 6 then (update_values (!l - 1) !h '-'); menu ()
          | 'p' ->  if !l < 32 then (update_values (!l + 1) !h '+'); menu ()
          | 'l' ->  if !h > 6 then (update_values !l (!h - 1) '-'); menu ()
          | 'm' ->  if !h < 16 then (update_values !l (!h + 1) '+'); menu ()
          | 'c' -> end_game ()
          | 'k' -> start ();
          | _ -> ingame := !ingame
    done;
  )



(* Détection Victoire/Defaite *)

exception Victoire;;
exception Defaite;;

let detection_victoire px py =
  if !l-1 = px && !h-1 = py then raise Victoire



(* Affichage en cas de Victoire/Defaite *)

let custom_txt color txt = 
  (let x = Graphics.size_x () in
   let y = Graphics.size_y() in
     Graphics.set_color color;
     Graphics.set_font "-*-fixed-medium-r-semicondensed--40-*-*-*-*-*-iso8859-1";
     Graphics.moveto (x/2 - 85) (y/2 + 60);
     Graphics.draw_string txt;
     Graphics.set_color (Graphics.rgb 0 0 0);
     Graphics.set_font "-*-fixed-medium-r-semicondensed--20-*-*-*-*-*-iso8859-1";
     Graphics.moveto (x/2 - 100) (y/2 - 30);
     Graphics.draw_string "Retour au menu : [K]";
     Graphics.moveto (x/2 - 100) (y/2 - 54);
     Graphics.draw_string "Quitter le jeu : [C]")


let std_txt color txt =
  (let x = Graphics.size_x () in
   let y = Graphics.size_y() in
     Graphics.set_color color;
     Graphics.set_font "fixed";
     Graphics.moveto (x/2 - 25) (y/2 + 40);
     Graphics.draw_string txt;
     Graphics.set_color (Graphics.rgb 0 0 0);
     Graphics.moveto (x/2 - 60) (y/2 - 30);
     Graphics.draw_string "Retour au menu : [K]";
     Graphics.moveto (x/2 - 60) (y/2 - 54);
     Graphics.draw_string "Quitter le jeu : [C]")


let affichage_victoire () = 
  (Graphics.clear_graph ();
   let green = Graphics.rgb 50 240 50 in
     try
       custom_txt green "Victoire !"
     with
       | _ -> std_txt green "Victoire !")


let ecran_victoire () =
  (affichage_victoire ();
   while !ingame = 2 do
     let touche = Graphics.read_key () in
       match touche with
         | 'c' -> end_game ()
         | 'k' -> ingame := 0; fin := 2
         | _ -> ingame := !ingame
   done)


let affichage_defaite () = 
  (Graphics.clear_graph ();
   let red = Graphics.rgb 240 50 50 in
     try
       custom_txt red "Defaite..."
     with
       | _ -> std_txt red "Defaite...")


let ecran_defaite () =
  (affichage_defaite ();
   while !ingame = 3 do
     let touche = Graphics.read_key () in
       match touche with
         | 'c' -> end_game ()
         | 'k' -> ingame := 0; fin := 2
         | _ -> ingame := !ingame
   done)



(* Affichage et gestion pacman/fantome *)

let fill_circle x y = Graphics.fill_circle (x*taille_case + upleftx + taille_case/2) (!uplefty - y*taille_case - taille_case/2) (taille_case / 3)


(* perso 0 -> pacman / perso 1 -> fantome *)
let affichage action perso = 
  match perso with
    | 0 ->
        (
          let x = !case_pacman mod !l in
          let y = !case_pacman / !l in
            match action with
              | 0 -> (Graphics.set_color couleur_fond; (* efface le pacman*) 
                      fill_circle x y;)
              | 1 -> (Graphics.set_color (Graphics.rgb 0 0 255); (* affiche le pacman*)
                      fill_circle x y;)
              | _ -> assert false
        )
    | 1 ->
        (
          let x = !case_fantome mod !l in (* coordonnée x du fantome *)
          let y = !case_fantome / !l in (* coordonnée y du fantome *)
            match action with
              | 0 -> (Graphics.set_color couleur_fond;
                      fill_circle x y;)
              | 1 -> (Graphics.set_color (Graphics.rgb 255 0 0);
                      fill_circle x y;)
              | _ -> assert false
        )
    | _ -> assert false


(* Fonction de test de deplacement avec dir (0=haut, 1=droite, 2=bas, 3=gauche) *)
let canGoTo dir case walls =
  try 
    let fx = case mod !l in (* coordonnée x *)
    let fy = case / !l in (* coordonnée y *)
      match dir with
        | 0 -> 
            if fy - 1 > (-1) && walls.(1).(fx).(fy-1) = false then true (* test si pas tout en haut et pas de mur au-dessus *)
            else false
        | 1 ->
            if fx + 1 < !l && walls.(0).(fx).(fy) = false then true (* test si pas tout a droite et pas de mur a droite *)
            else false
        | 2 -> 
            if fy + 1 < !h && walls.(1).(fx).(fy) = false then true (* test si pas tout en bas et pas de mur en-dessous *)
            else false
        | 3 -> 
            if fx - 1 > (-1) && walls.(0).(fx-1).(fy) = false then true (* test si pas tout a gauche et pas de mur a gauche *)
            else false
        | _ -> false
  with 
    | _ -> false


(* Fonction pour actualiser l'affichage et la position du pacman *)
let move dir px py = 
  (affichage 0 0; (* efface l'ancien pacman *)
   (match dir with
     | 0 -> case_pacman := (py-1) * !l + px
     | 1 -> case_pacman := (py) * !l + (px + 1)
     | 2 -> case_pacman := (py + 1) * !l + px
     | _ -> case_pacman := (py) * !l + (px - 1)); (* actualise sa position *)
   affichage 1 0) (* affiche le pacman *)


(* Gestion des deplacements/collisions pacman *)
let mouvement dir mur_present = 
  let px = !case_pacman mod !l in (* coordonnée x du pacman *)
  let py = !case_pacman / !l in (* coordonnée y du pacman *)
    if dir = 4 then affichage 1 0 (* ne change pas la position *)
    else (if canGoTo dir !case_pacman mur_present
          then move dir px py else Graphics.sound 500 500)



(* Fonctions pour trouver le chemin entre le fantome et le pacman *)

let rec calc_path case_next prev_case walls = 
  if case_next = !case_pacman then true
  else
    (if canGoTo 0 case_next walls && (case_next - !l <> prev_case) && (calc_path (case_next - !l) case_next walls) then true

     else if canGoTo 1 case_next walls && (case_next + 1 <> prev_case) && (calc_path (case_next + 1) case_next walls) then true

     else if canGoTo 2 case_next walls && (case_next + !l <> prev_case) && (calc_path (case_next + !l) case_next walls) then true

     else if canGoTo 3 case_next walls && (case_next - 1 <> prev_case) && (calc_path (case_next - 1) case_next walls) then true

     else false)


let find_path walls =
  if canGoTo 0 !case_fantome walls && calc_path (!case_fantome - !l) !case_fantome walls then 0
  else if canGoTo 1 !case_fantome walls && calc_path (!case_fantome + 1) !case_fantome walls then 1
  else if canGoTo 2 !case_fantome walls && calc_path (!case_fantome + !l) !case_fantome walls then 2
  else if canGoTo 3 !case_fantome walls && calc_path (!case_fantome - 1) !case_fantome walls then 3
  else 4


let move_f dir fx fy = 
  (affichage 0 1; (* efface le fantome *)
   (match dir with
     | 0 -> case_fantome := (fy-1) * !l + fx
     | 1 -> case_fantome := (fy) * !l + (fx + 1)
     | 2 -> case_fantome := (fy + 1) * !l + fx
     | _ -> case_fantome := (fy) * !l + (fx - 1)); (* actualise sa position *)
   affichage 1 1) (* affiche le fantome *)


let mouvement_fantome dir mur_present = 
  let fx = !case_fantome mod !l in (* coordonnee x du fantome *)
  let fy = !case_fantome / !l in (* coordonnee y du fantome *)
    if dir = 4 then affichage 1 1 (* ne change pas la position *)
    else (if canGoTo dir !case_fantome mur_present
          then move_f dir fx fy)



(* Boucles principales *)

let gestion_pacman mur_present =
  (
    let _ = affichage 1 0 in
      try
        while !fin = 0 do
          let px = !case_pacman mod !l in (* coordonnée x du pacman *)
          let py = !case_pacman / !l in (* coordonnée y du pacman *)

            (* On test la victoire/defaite avant la boucle pour eviter d'avoir a reappuyer sur une touche pour afficher la fenetre de Victoire/Defaite : *)
            detection_victoire px py; 
            if !case_pacman = !case_fantome then raise Defaite;
            if !fin = 2 then raise Defaite;
            let touche = Graphics.read_key () in
              match touche with
                | 'z' -> mouvement 0 mur_present (* mouvement haut *)
                | 'd' -> mouvement 1 mur_present (* mouvement droite *)
                | 's' -> mouvement 2 mur_present (* mouvement bas *)
                | 'q' -> mouvement 3 mur_present (* mouvement gauche *)
                | 'c' -> end_game () (* ferme la fenetre *)
                | 'k' -> ingame := 0; fin := 2
                | _ -> mouvement 4 mur_present (* aucun mouvement *)
        done;
      with 
        | Victoire -> fin := 1; ingame := 2
        | Defaite -> fin := 2; ingame := 3
  )


let rec ghost_thread(mur_present) =
  try
    let _ = affichage 1 1 in
      Unix.sleep 1;
      if !ingame <> 1 then Thread.exit();
      let direction = find_path mur_present in
        if !fin = 1 then raise Victoire
        else 
          (mouvement_fantome direction mur_present;
           if !case_fantome = !case_pacman then raise Defaite;
           ghost_thread(mur_present))
  with
    | Victoire -> Thread.exit()
    | Defaite -> (fin := 2; ingame := 3; affichage_defaite (); Thread.exit())
    | _ -> Thread.exit()


let main () = 
  let _ = open_window in
    while !loop = 1 do
      (
        if !ingame = 0 then (* Menu de depart *)
          menu ()
        else if !ingame = 1 then (* Phase de jeu *)
          (
            let lab = generate_lab () in
            let _ = trace_lab lab in
            let _ = Thread.create ghost_thread(lab) in
              gestion_pacman lab
          )
        else if !ingame = 2 then (* Ecran de victoire *)
          ecran_victoire ()
        else (* Ecran de defaite *)
          ecran_defaite ()
      )
    done
;;


let _ = main ()
