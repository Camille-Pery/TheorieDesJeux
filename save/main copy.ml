open Graphics;;

type trait = {
  x1 : int;
  y1 : int;
  x2 : int;
  y2 : int;
  next : int list;
  color : color;
}

type fraction={
  num :int;
  det :int;
}

type arbres = {
  bases :trait list;
  contenu : trait list;
}

exception Quit

let ligneBase = ref { x1 = 0; x2 = 500; y1 = 100; y2 = 100; next = []; color = black };;
let tabLigne= ref [];; (*contient toute les lignes même celle qui n'existe plus*)
let i =ref 1;;
let state=ref 0;;
let actual_color=ref red;;
let genx1 =ref 250;;
let geny1 =ref 100;;
let genx2 =ref 250;;
let geny2 =ref 200;;
let actual_player=ref 1;;
let new_x=ref None;;
let new_y=ref None;;
let num_point=ref 0;;

let rec pgcd a b =
  if b = 0 then a else pgcd b (a mod b)

let valueFraction frac=(float_of_int frac.num) /. (float_of_int frac.det)

let printfFraction frac =let pgcddetnum=pgcd frac.num frac.det in Printf.printf "%d/%d\n" (frac.num/pgcddetnum) (frac.det/pgcddetnum)

let rec printTab tab =
  match tab with 
  |[]->()
  |t::q->Printf.printf "%d," t ; printTab q

let printTrait trait=
  Printf.printf "x1=%d y1=%d x2=%d y2=%d next = [" trait.x1 trait.y1 trait.x2 trait.y2 ;
  printTab trait.next;
  Printf.printf "]\n";
  flush stdout


let rec printTabTrait tab=
  match tab with
  |[]->()
  |t::q->printTrait t;printTabTrait q

let rec draw_trait ligne =
  set_color ligne.color;
  set_line_width 5;
  moveto ligne.x1 ligne.y1;
  lineto ligne.x2 ligne.y2;
  set_color black ;
  fill_circle ligne.x1 ligne.y1 6;
  fill_circle ligne.x2 ligne.y2 6;;

let printSelect list =
  if !i >= List.length list then i:=0;
  if !i<0 then i:=List.length list -1;
  if List.length list >=1 then (let ligneChoisit= List.nth list !i 
  in (if (!state=0 && !num_point=0)
    then set_color cyan
    else set_color yellow;
    fill_circle ligneChoisit.x1 ligneChoisit.y1 6; 
    if (!state=0 && !num_point=1)
      then set_color cyan
      else set_color yellow;
    fill_circle ligneChoisit.x2 ligneChoisit.y2 6))

let rec draw lignes =
  match lignes with
  | [] -> ()
  | t::q -> draw_trait t; draw q;;

let rec print tab=
match tab with 
|[]->()
|ligne::q ->Printf.printf "x1=%d x2=%d y1=%d y2=%d \n" ligne.x1 ligne.x2 ligne.y1 ligne.y2; print q

let rec printBase tab=
match tab with 
|[]->Printf.printf "Fin de la base"
|t::q -> Printf.printf "%d  \n" t; printBase q

let rec get_all_next tab=
  match tab with 
  |[]->[]
  |t::q->(List.nth !tabLigne t)::get_all_next q


let rec get_all_ligne l nlist res=
  match l with
  | [] -> res
  | t::q -> 
      if not (List.mem t nlist) then 
        get_all_ligne ((get_all_next t.next) @ q) (nlist @ [t]) (res@[t])
      else 
        get_all_ligne q nlist res;;

let rec get_all_base l nlist allbase=
  match l with
  | [] -> allbase
  | t::q -> 
    if not (List.mem t nlist) then 
      if (t.y1=100 || t.y2=100) then get_all_base ((get_all_next t.next) @ q) (nlist @ [t]) (allbase@[t])
      
      else get_all_base ((get_all_next t.next) @ q) (nlist @ [t]) allbase
    else 
      get_all_base q nlist allbase;;

let changePosIndex list bonus=
 i:=(!i+bonus+(List.length list)) mod (List.length list);
 if !i=0 then 
  match bonus with
  |1->i:=1
  |_->i:=(List.length list - 1)

let rec remove x lst =
    match lst with
    | [] -> []
    | y :: ys when y == x -> remove x ys
    | y :: ys -> y :: remove x ys

let rec changeNext tab x =
  match tab with 
  |[]->[]
  |t::q when t=x->changeNext q x
  |t::q->t::changeNext q x

let rec delete tab x=
  match tab with 
  |[]->[]
  | { x1; y1; x2; y2; next; color } as t :: rest ->
    let new_next = changeNext next x in
    { t with next = new_next } :: delete rest x

let rec findIndex tab x =
  match tab with 
  |[]->failwith "L'élément n'est pas dans le tableau"
  |t::q when (t.x1=x.x1 && t.x2=x.x2 && t.y1=x.y1 && t.y2=x.y2)-> 0
  |t::q->1+(findIndex q x)

let delete_element x=
  if x = !ligneBase then (Printf.printf "On ne peux pas suprimer le sol\n";flush stdout)
  else
    (tabLigne:=delete !tabLigne (findIndex !tabLigne x);
    ligneBase:={!ligneBase with next=remove (findIndex !tabLigne x) !ligneBase.next };
    i:=1)

let isLink x y ligne =
  if x=ligne.x1 && y=ligne.y1 then true
  else 
    if x=ligne.x2 && y=ligne.y2 then true
    else false


let rec genereTab tab i res allLigne=
    match tab with 
    |[]->res
    |t::q-> if  (List.mem t allLigne) && ((isLink !genx1 !geny1 t) || (isLink !genx2 !geny2 t)) then genereTab q (i+1) (i::res) allLigne
            else genereTab q (i+1) res allLigne

let rec ajouteLigne tab i ligne allLigne=
  match tab with 
  |[]->if ligne.y1=100 || ligne.y2=100 then (ligneBase:= {!ligneBase with next= (i::!ligneBase.next)};Printf.printf "%d\n" (List.length !tabLigne) );[ligne]
  |t::q->if (List.mem t allLigne) && ((isLink !genx1 !geny1 t) || (isLink !genx2 !geny2 t)) then {t with next = i::t.next}::(ajouteLigne q i ligne allLigne)
          else t::(ajouteLigne q i ligne allLigne)


let add_line () =
  let tab=genereTab !tabLigne 0 [] (get_all_ligne [!ligneBase] [] [])
  and allLigne=get_all_ligne [!ligneBase] [] [] 
  in let newLigne={x1= !genx1 ; x2= !genx2 ; y1= !geny1 ; y2= !geny2 ; color= !actual_color ; next = tab}
  in tabLigne:= (ajouteLigne !tabLigne (List.length !tabLigne) newLigne allLigne)

let print_etat ()=
  moveto 440 480;
  set_color black;
  match !state with
  |0->draw_string "Creation"
  |1->if !actual_player =0 then draw_string "Tour Rouge" else draw_string "Tour Bleue"
  |_-> failwith "la variable state ne devrait pas avoir cette valeur"

let show_color ()=
moveto 360 460;
if !state=0 then 
  (draw_string "Couleur Actuelle :";
if !actual_color = red then draw_string "red"
else if !actual_color = blue then draw_string "blue"
else if !actual_color = green then draw_string "green"
)

let rec get_all_playable_ligne_aux list color=
  match list with
  |[]->[]
  |t::q-> if t.color=green || t.color=color then t::(get_all_playable_ligne_aux q color) else get_all_playable_ligne_aux q color

let get_all_playable_ligne list =
  match !state with
  |0->list
  |1->if !actual_player=0 then get_all_playable_ligne_aux list red else get_all_playable_ligne_aux list blue
  |_->failwith "la variable state ne devrait pas avoir cette valeur"

let show_new_point () =
  if !state=0 then 
  match (!new_x,!new_y) with
  |(None,_)->()
  |(_,None)->()
  |(Some(x),Some(y))->set_color cyan; draw_circle x y 6 

let create_playground_4 ()=
genx1:=200;
  genx2:=200;
  geny1:=200;
  geny2:=200;
  actual_color:=blue;
  add_line ();
 genx1:=300;
  genx2:=300;
  geny1:=300;
  geny2:=200;
  actual_color:=red;
  add_line ();
 genx1:=300;
  genx2:=300;
  geny1:=300;
  geny2:=300;
  actual_color:=blue;
  add_line ();
 genx1:=200;
  genx2:=200;
  geny1:=200;
  geny2:=300;
  actual_color:=red;
  add_line ();
 genx1:=198;
  genx2:=200;
  geny1:=200;
  geny2:=300;
  actual_color:=blue;
  add_line ();;



let create_playground_2 ()=
genx1:=200;
genx2:=200;
geny1:=100;
geny2:=400;
actual_color:=blue;
add_line ();
genx1:=300;
genx2:=300;
geny1:=100;
geny2:=400;
actual_color:=red;
add_line ()

let create_playground_3 ()=
genx1:=200;
genx2:=200;
geny1:=100;
geny2:=200;
actual_color:=blue;
add_line ();
genx1:=300;
genx2:=300;
geny1:=100;
geny2:=200;
actual_color:=red;
add_line ();
genx1:=200;
genx2:=200;
geny1:=200;
geny2:=300;
actual_color:=red;
add_line ();
genx1:=300;
genx2:=300;
geny1:=200;
geny2:=300;
actual_color:=blue;
add_line ();
genx1:=200;
genx2:=200;
geny1:=300;
geny2:=400;
actual_color:=blue;
(*add_line ();
genx1:=200;
genx2:=300;
geny1:=400;
geny2:=300;
actual_color:=red;*)
add_line ();;


let get_color color =
  if color = red then "red"
  else if color = blue then "blue"
  else if color = green then "green"
  else if color = black then "black"
  else "unknown"
;;

let print_ligne ligne=
if ligne.color=black then () else Printf.printf("\n genx1:=%d;
  genx2:=%d;
  geny1:=%d;
  geny2:=%d;
  actual_color:=%s;
  add_line ();") ligne.x1 ligne.x2 ligne.y1 ligne.y2 (get_color ligne.color)
;;

let rec print_lignes tab=
  match tab with
  |[]->Printf.printf ";";flush stdout
  |t::q->print_ligne t ; print_lignes q
;;

let add_ligne_during_process list=
if !state=0 then(
  if !i >= List.length list then i:=0;
if !i<0 then i:=List.length list -1;
if List.length list >=1 then (let ligneChoisit= List.nth list !i 
in (  
  if (!num_point=0) 
    then (genx2:=ligneChoisit.x1 ;geny2:=ligneChoisit.y1)
    else if(!num_point=1) then (genx2:=ligneChoisit.x2 ;geny2:=ligneChoisit.y2) 
        else match !new_x with 
            |None->()
            |Some(x)->genx2:=x;geny2:=100
  ) ;
  match (!new_x,!new_y) with 
  |(None,_)->()
  |(_,None)->()
  |(Some(x),Some(y))->genx1:=x;geny1:=y; add_line ()
))


let create_playground_1 ()=
  
  (* Création de nouvelles lignes avec des couleurs valides *)
  genx1:=250;
  genx2:=250;
  geny1:=100;
  geny2:=200;
  actual_color:=green;
  add_line ();
  genx1:=250;
  genx2:=250;
  geny1:=200;
  geny2:=300;
  actual_color:=red;
  add_line ();
  genx1:=250;
  genx2:=250;
  geny1:=300;
  geny2:=400;
  actual_color:=blue;
  add_line ();
  genx1:=250;
  genx2:=350;
  geny1:=200;
  geny2:=200;
  actual_color:=red;
  add_line ();
  genx1:=350;
  genx2:=250;
  geny1:=200;
  geny2:=300;
  actual_color:=blue;
  add_line ()

let end_game ()=
  Printf.printf "Le joueur";
  if !actual_player =1 then Printf.printf " Rouge " else Printf.printf " Bleue ";
  Printf.printf "à gagné !!!\n";
  raise Quit

(*CALCUL DES VALEURS DU JEU*)

let updateArbre ligne notIn=
  let base=get_all_base [ligne] notIn []
  in {bases=base; contenu=[]}

let rec calculValeur2SubTree n1 n2 =
   if n1.det < n2.det then calculValeur2SubTree {num=2*n1.num;det=2*n1.det} n2
     else if n1.det >n2.det then calculValeur2SubTree n1 {num=2*n2.num;det=2*n2.det} 
       else if n1.num+1=n2.num then {num=2*n1.num+1;det=2*n2.det} 
         else failwith "Ha" 

let rec getAllArbre toucheSol allLigne =
  match toucheSol with
  |[]->[]
  |t::q->if not (List.mem t allLigne) then let new_arbre=updateArbre t allLigne
  in new_arbre::(getAllArbre q (allLigne @ new_arbre.bases))
  else getAllArbre q allLigne
;;

let rec calculBlue arbre allBlue notIn max =
  match allBlue with
  |[]->max
  |t::q->let test=calculArbre arbre (notIn@[t])  in
  if valueFraction (test) > valueFraction (max) then calculBlue arbre q notIn test 
  else  calculBlue arbre q notIn max 

and bestSousPlayBlue arbre allBlue notIn=
if (allBlue=[]) then None
else Some(calculBlue arbre allBlue notIn {num=0-max_int;det=1})

and calculRed arbre allRed notIn min =
  match allRed with
  |[]->min
  |t::q->let test=calculArbre arbre (notIn@[t]) in
  if valueFraction (test) < valueFraction (min) then calculRed arbre q notIn test 
  else  calculRed arbre q notIn min


and bestSousPlayRed arbre allRed notIn=
if (allRed=[]) then None
else Some(calculRed arbre allRed notIn {num=max_int;det=1})

and calculArbre arbre notIn=
if arbre.bases=[] then {num=0;det=1} else(
  let allligne=get_all_ligne [List.nth arbre.bases 0] notIn [] in
  if(allligne=[])then {num=0;det=1}
  else(
  let minRouge= bestSousPlayRed arbre (get_all_playable_ligne_aux allligne red) notIn
  and maxBlue=bestSousPlayBlue arbre (get_all_playable_ligne_aux allligne blue) notIn
in match (maxBlue,minRouge) with
|(None,None)->{num=0;det=1}
|(Some(n),None)->{num=(n.num+1);det=1}
|(None,Some(n))->{num=(n.num-1);det=1}
|(Some(n1),Some(n2))->calculValeur2SubTree n1 n2))
;;

let rec someFrac n1 n2 =
  if n1.det < n2.det then someFrac {num=2*n1.num;det=2*n1.det} n2
  else if n1.det >n2.det then someFrac n1 {num=2*n2.num;det=2*n2.det} 
    else ({num=n2.num+n1.num;det=n2.det})
   


let rec calculValeurRec allArbre notIn=
  match allArbre with
  |[]->{num=0;det=1}
  |t::q->someFrac (calculArbre t notIn ) (calculValeurRec q notIn)

  let calculValeur notIn =
    let allArbre= getAllArbre (get_all_next  !ligneBase.next) notIn in calculValeurRec allArbre notIn
  ;;

let rec bestPlayRec allPlayableLigne valeur choix =
  match allPlayableLigne with
  |[]->choix
  |t::q->let newres=calculValeur ([!ligneBase]@[t]) in 
            if (!actual_player=1 && newres>valeur) then bestPlayRec q newres t
            else if (!actual_player=0 && newres<valeur) then bestPlayRec q newres t
              else bestPlayRec q valeur choix

let bestPlay allPlayableLigne= 
  let deleteLigne=
  match allPlayableLigne with
  |[]->failwith "ne devrait pas arriver"
  |t::q->bestPlayRec q (calculValeur ([!ligneBase]@[t])) t 
  in delete_element deleteLigne
 



    
let () =
  open_graph " 500x500";
  create_playground_3 ();
  let rec loop () =
    clear_graph ();
    print_etat ();
    show_color();
    show_new_point();
    let ligneRes = get_all_ligne [!ligneBase] [] [] in  (* Obtenir toutes les lignes sans doublons *)
    draw ligneRes;  (* Dessiner toutes les lignes *)
    let ligneRes_player=get_all_playable_ligne ligneRes
    in printSelect ligneRes_player;(* Dessiner des point jaune sur le trait que l'ont veux supprimer*)
    if ligneRes_player=[] then end_game();
    let event = wait_next_event [Button_down;Key_pressed] in
    if event.keypressed
    then
        match event.key with
        |'x'->raise Quit
        |'a'->i:=!i + 1;loop()
        |'e'->i:=!i - 1;loop ()
        |'z'->delete_element (List.nth ligneRes_player !i) ;if !state=1 then actual_player:=(!actual_player + 1) mod 2;loop()
        |'r'->actual_color:=red;loop()
        |'b'->actual_color:=blue;loop()
        |'g'->actual_color:=green;loop()
        |'s'->state:=1;loop()
        |'p'->print_lignes ligneRes;Printf.printf "%d\n" (List.length !ligneBase.next);loop()
        |'c'->add_ligne_during_process ligneRes;loop()
        |'j'->num_point:=(!num_point+1)mod 3;loop()
        |'i'->Printf.printf "La valeur de l'arbre est :";printfFraction (calculValeur [!ligneBase]);flush stdout ;loop()
        |'w'->if (!state=1) then bestPlay ligneRes_player;if !state=1 then actual_player:=(!actual_player + 1) mod 2;loop()
        |_-> loop ()
    else
        new_x:=Some(event.mouse_x);
        new_y:=Some(event.mouse_y);
        Printf.printf "x: %d ; y: %d \n" event.mouse_x event.mouse_y;
        flush stdout;
    loop ()  (* Appel récursif pour attendre et traiter les événements *)

  in try loop () with Quit-> close_graph ();;
