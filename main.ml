open Graphics;;

(*définition d'objet utile pour le code*)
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

type result ={
  number :fraction option;
  etoile :int;
  up :int;
  upetoile :int;
}


type arbres = {
  bases :trait list;
  contenu : trait list;
}

(*exeception défini pour quitter la fenêtre*)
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

(*Code pour les fractions*)

let rec pgcd a b =
  if b = 0 then a else pgcd b (a mod b)

let valueFraction frac=(float_of_int frac.num) /. (float_of_int frac.det)

let negativFraction frac= {num=0-frac.num;det=frac.det}

let printfFraction frac =let pgcddetnum=pgcd frac.num frac.det in 
let updatePgcd=if pgcddetnum < 0 then 0-pgcddetnum else pgcddetnum 
in if (frac.det/updatePgcd)=1 then Printf.printf "%d" (frac.num/updatePgcd)
else Printf.printf "%d/%d" (frac.num/updatePgcd) (frac.det/updatePgcd)


let print_result r1=
(match r1.number with 
|None->printfFraction {num=0;det=1}
|Some(n)->printfFraction n);
Printf.printf " + ";

Printf.printf "%d * + " r1.etoile;

Printf.printf "%d up + " r1.up;

Printf.printf "%d up*\n" r1.upetoile

let rec sommeFrac n1 n2 =
  if n1.det < n2.det then sommeFrac {num=2*n1.num;det=2*n1.det} n2
  else if n1.det >n2.det then sommeFrac n1 {num=2*n2.num;det=2*n2.det} 
    else ({num=n2.num+n1.num;det=n2.det})


  (*Fonction pour comparer des fraction 
    |0 si égale 
    |-1 si gauche plus grande 
    |1 si droite plus grande
  *)
let compare_fraction f1 f2 =
  if valueFraction f1 = valueFraction f2 then 0
  else if valueFraction f1 > valueFraction f2 then -1
  else 1


(*Code pour les results*)

let somme_Some_Fraction f1 f2 =
  match (f1,f2) with
  |None,None->None
  |Some(n),None->Some(n)
  |None,Some(n)->Some(n)
  |Some(n1),Some(n2)->Some(sommeFrac n1 n2)

let create_result_number fraction = 
  { number=Some(fraction);etoile=0;up=0;upetoile=0}

let create_result_etoile etoile =
  { number=None;etoile=etoile;up=0;upetoile=0}

let somme_result result1 result2=
  {number=somme_Some_Fraction result1.number result2.number;etoile= result1.etoile lxor result2.etoile;up= result1.up+result2.up;upetoile= result1.upetoile+result2.upetoile}

let somme_result_simplification result1 result2 =
  let somme=somme_result result1 result2 in(
  match somme.etoile,somme.upetoile with 
  |1,n when n>0->{number=somme.number;etoile=0;up=somme.up +1;upetoile= somme.upetoile -1}
  |1,n when n<0->{number=somme.number;etoile=0;up=somme.up -1;upetoile= somme.upetoile + 1 }
  |_,_->somme)

let compare_Some_Frac r1 r2=
  match (r1,r2) with
  |None,None->0
  |Some(n),None->compare_fraction n {num=0;det=1}
  |None,Some(n)->compare_fraction {num=0;det=1} n
  |Some(n1),Some(n2)->compare_fraction n1 n2

let compare_possible r1 r2 =
  match r1.etoile,r2.etoile with
  |0,0->0
  |n,0->1
  |0,n->1
  |n1,n2->0
  

let compare_2_nombre n1 n2=
if n1 =n2 then 0
else if n1>n2 then -1
else 1

let compare_result r1 r2 color=
  if (compare_possible r1 r2 )=0 then(
    let test = compare_Some_Frac r1.number r2.number in
    if test =0 then(if color=1 then compare_2_nombre r1.etoile r2.etoile else 0 -(compare_2_nombre r1.etoile r2.etoile))
    else test)
  else 2 (*cas ou on tente de comparé 0 et "*" *)

let get_Number r1 =
  match r1.number with
  |None->failwith "get_Number"
  |Some(n)-> n

let negativResult r=match r.number,r.etoile with
|None,0->r
|Some(n),0->{number=Some(negativFraction n);etoile=0;up=0;upetoile=0}
|None,n->failwith "pas implémenter negativResult"
|Some(n1),n2->failwith "pas implémenter negativResult number+étoile non null"


 (*Reste*)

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

let get_x_when_y_cent ligne =
  if ligne.y1=100 then ligne.x1
  else if ligne.y2=100 then ligne.x2
  else failwith "la branche ne touche pas le sol"

let rec get_all_base l nlist allbase x=
  match l with
  | [] -> allbase
  | t::q -> 
    if not (List.mem t nlist) then 
      if ((t.y1=100 && t.x1!=x) || (t.y2=100 && t.x2!=x)) then get_all_base ((get_all_next t.next) @ q) (nlist @ [t]) (allbase@[t]) x
      
      else get_all_base ((get_all_next t.next) @ q) (nlist @ [t]) allbase x
    else 
      get_all_base q nlist allbase x;;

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
  |[]->if ligne.y1=100 || ligne.y2=100 then (ligneBase:= {!ligneBase with next= (i::!ligneBase.next)});[ligne]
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


let get_color color =
  if color = red then "red"
  else if color = blue then "blue"
  else if color = green then "green"
  else if color = black then "black"
  else "unknown"
;;

let print_ligne ligne=
if ligne.color=black then () else Printf.printf("%d %d %d %d %s\n") ligne.x1 ligne.x2 ligne.y1 ligne.y2 (get_color ligne.color)
;;

let rec print_lignes tab=
  match tab with
  |[]->flush stdout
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



let end_game ()=
  Printf.printf "Le joueur";
  if !actual_player =1 then Printf.printf " Rouge " else Printf.printf " Bleue ";
  Printf.printf "à gagné !!!\n";
  raise Quit

(*CALCUL DES VALEURS DU JEU*)

let updateArbre ligne notIn=
  let base=ligne::(get_all_base (get_all_next ligne.next) (ligne::notIn) [] (get_x_when_y_cent ligne))
  in {bases=base; contenu=[]}

let rec getAllArbre toucheSol allLigne =
  match toucheSol with
  |[]->[]
  |t::q->if not (List.mem t allLigne) then let new_arbre=updateArbre t allLigne
  in new_arbre::(getAllArbre q (allLigne @ new_arbre.bases))
  else getAllArbre q allLigne
;;

let rec findCenter n1 n2 test=
  if valueFraction n2 < valueFraction n1 then findCenter n2 n1 test
  else( if valueFraction test> valueFraction n1 && valueFraction test < valueFraction n2 then test
    else if valueFraction test <= valueFraction n1 then findCenter n1 n2 {num=test.num+1;det=test.det}
    else if valueFraction test >= valueFraction n2 then findCenter n1 n2 {num=test.num;det=2*test.det}
    else(failwith "find center (Ne doit pas arriver)")
);;

let rec reduceValue n1 n2 =
  if valueFraction n1 > 1.0 && valueFraction n2 > 1.0 then sommeFrac {num=1;det=1} (reduceValue {num=n1.num-n1.det; det=n1.det} {num=n2.num-n2.det;det=n2.det} ) 
  else (findCenter n1 n2 {num=1;det=1})

let rec takeCenter n1 n2 =
if(n1.num<0 && n2.num>0)||(n2.num<0 && n1.num>0) then {number=Some({num=0;det=1});etoile=0;up=0;upetoile=0}
else if n1.num<=0 && n2.num<=0 then negativResult (takeCenter {num=0-n1.num;det=n1.det} {num=0-n2.num;det=n2.det})
else create_result_number (reduceValue n1 n2)
;;

let rec calculValeur2SubTree_Number n1 n2 =
  if n1.det < n2.det then calculValeur2SubTree_Number {num=2*n1.num;det=2*n1.det;} n2
    else if n1.det >n2.det then calculValeur2SubTree_Number n1 {num=2*n2.num;det=2*n2.det} 
      else if n1.num+1=n2.num then create_result_number {num=2*n1.num+1;det=2*n2.det} 
        else if (n1.num=n2.num) && (n1.det=n2.det) then ({number=Some(n1);etoile=1;up=0;upetoile=0})
          else takeCenter n1 n2
  ;;

let rec basesNotInArbre arbreBase base=
  match base with
  |[]->[]
  |t::q-> if List.mem t arbreBase then (basesNotInArbre arbreBase q) else t::(basesNotInArbre arbreBase q)

let rec calculValeur2SubTree_Nimber n1 e1 n2 e2 =
  if n1.det=n2.det && n1.num=n2.num then {number=Some(n1);etoile=e1+1;up=0;upetoile=0}
  else failwith "pas implémenté calculValeur2SubTree_Nimber"

let calculValeur2SubTree r1 r2 =
  match r1.number,r1.etoile,r1.up,r1.upetoile,r2.number,r2.etoile,r2.up,r2.upetoile with
  |None,0,0,0,None,0,0,0->failwith "calculValuer2SubTree :Null"
  |Some(n),0,0,0,None,0,0,0->failwith "calculValuer2SubTree :Some(n1)"
  |None,0,0,0,Some(n),0,0,0->failwith "calculValuer2SubTree :Some(n2)"
  |Some(n1),0,0,0,Some(n2),0,0,0 when n1.det=3->{number=None;etoile=0;up=0;upetoile=1}
  |Some(n1),0,0,0,Some(n2),0,0,0 when n2.det=3->{number=None;etoile=0;up=0;upetoile=(-1)}
  |Some(n1),0,0,0,Some(n2),0,0,0->calculValeur2SubTree_Number n1 n2
  |Some(n1),e1,0,0,Some(n2),e2,0,0->calculValeur2SubTree_Nimber n1 e1 n2 e2
  |_->(print_result r1;print_result r2;failwith "pas encore implémenté calculValeur2SubTree")

let rec calculBlue arbre allBlue notIn max_val =
  match allBlue with
  |[]->max_val
  |t::q->let test=calculValeur (notIn@[t]) arbre.bases in let compareRes = compare_result test max_val 1 in
  if compareRes =(-1) then calculBlue arbre q notIn test 
  else if compareRes =2 then {number=Some({num=1;det=3});etoile=0;up=0;upetoile=0} (*valeur impossible*)
    else calculBlue arbre q notIn max_val

and bestSousPlayBlue arbre allBlue notIn=
if (allBlue=[]) then None
else Some(calculBlue arbre allBlue notIn (create_result_number {num=0-max_int;det=1})
)

and calculRed arbre allRed notIn min_val =
  match allRed with
  |[]->min_val
  |t::q->let test=calculValeur (notIn@[t]) arbre.bases in let compareRes = compare_result test min_val (-1) in
  if compareRes =1 then calculRed arbre q notIn test 
  else if compareRes=2 then {number=Some({num=(-1);det=3});etoile=0;up=0;upetoile=0} (*valeur impossible*)
    else  calculRed arbre q notIn min_val


and bestSousPlayRed arbre allRed notIn=
if (allRed=[]) then None
else Some(calculRed arbre allRed notIn (create_result_number {num=max_int;det=1}))


and calculArbre arbre notIn=
if arbre.bases=[] then (create_result_number {num=0;det=1}) else(
  let allligne=get_all_ligne [List.nth arbre.bases 0] notIn [] in
  if(allligne=[])then (create_result_number {num=0;det=1})
  else(
  let minRouge= bestSousPlayRed arbre (get_all_playable_ligne_aux allligne red) notIn
  and maxBlue=bestSousPlayBlue arbre (get_all_playable_ligne_aux allligne blue) notIn
in match (maxBlue,minRouge) with
|(None,None)->create_result_number {num=0;det=1}
|(Some(n),None)->let number = get_Number n in create_result_number {num=number.num+1;det=1}
|(None,Some(n))->let number = get_Number n in create_result_number {num=number.num-1;det=1}
|(Some(n1),Some(n2))->(calculValeur2SubTree n1 n2)))
   

 and calculValeurRec allArbre notIn bases=
  match allArbre with
  |[]->(create_result_number {num=0;det=1})
  |t::q->somme_result_simplification (calculArbre t (notIn@(basesNotInArbre t.bases bases))) (calculValeurRec q notIn bases) 

  and calculValeur notIn bases=
    let allArbre= getAllArbre bases notIn in  (calculValeurRec allArbre notIn bases)
  ;;

(*Permet de comparé les valeur mais cette fois ci en pouvant comparé 0 et étoile 
  si newRes > valeur alors cela retoune -1 
  si newRes =valeur retourne 0
  si newRes < valeur retourne -1
*)

let best_Play_compare newres valeur =
  let compare_number=compare_Some_Frac newres.number valeur.number in
    if compare_number !=0 then compare_number
    else(
     let compare_up=compare_2_nombre newres.up valeur.up in
        if compare_up !=0 then compare_up 
        else (
          match newres.etoile,newres.upetoile,valeur.etoile,valeur.upetoile with
          |0,0,0,0->0
          |0,0,n1,_ when n1!=0->if !actual_player=1 then -1 else 1
          |0,0,_,n2 when n2!=0->if !actual_player=1 then -1 else 1
          |n1,_,0,0 when n1!=0->if !actual_player=1 then 1 else -1
          |_,n2,0,0 when n2!=0->if !actual_player=1 then 1 else -1
          |_,_,_,_->(Printf.printf "jsuisla";0)
        ) 
    )


let rec bestPlayRec allPlayableLigne valeur choix =
  match allPlayableLigne with
  |[]->choix
  |t::q->let newres=calculValeur ([!ligneBase]@[t]) (get_all_next  !ligneBase.next) in print_result newres; print_result valeur;
            (if (!actual_player=1 && (best_Play_compare newres valeur)=(-1)) then bestPlayRec q newres t
            else if (!actual_player=0 && (best_Play_compare newres valeur)=1) then bestPlayRec q newres t
              else bestPlayRec q valeur choix)

let bestPlay allPlayableLigne= 
  let deleteLigne=
  match allPlayableLigne with
  |[]->failwith "ne devrait pas arriver"
  |t::q->bestPlayRec q (calculValeur ([!ligneBase]@[t]) (get_all_next  !ligneBase.next)) t 
  in delete_element deleteLigne

  (*Parseur afin de générer le jeu*)

let graphics_color_of_string s =
  match String.lowercase_ascii s with
  | "red" -> Graphics.red
  | "blue" -> Graphics.blue
  | "green" -> Graphics.green
  | "black" -> Graphics.black
  | _ -> failwith "une des couleur mise dans le parseur n'est pas autorisé"
  
let parseur filename=
  let ic = open_in filename in
    try
      while true do
        let line = input_line ic in
        let data = String.split_on_char ' ' line in
        match data with
        | [a; b; c; d; e] ->
          (genx1:=int_of_string a;
          genx2:=int_of_string b;
          geny1:=int_of_string c;
          geny2:=int_of_string d;
          actual_color:= graphics_color_of_string e;
          add_line ()
          )
        | _ ->
            Printf.eprintf "Erreur : ligne invalide -> %s\n" line
        done
    with End_of_file ->
      close_in ic
    
    
let () =
  open_graph " 500x500";
  if Array.length Sys.argv < 2 then
    parseur "jeu/jeu.txt"
  else parseur Sys.argv.(1);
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
        |'p'->print_lignes ligneRes;loop()
        |'c'->add_ligne_during_process ligneRes;loop()
        |'j'->num_point:=(!num_point+1)mod 3;loop()
        |'i'->Printf.printf "La valeur de l'arbre est :";print_result (calculValeur [!ligneBase] (get_all_next  !ligneBase.next));flush stdout ;loop()
        |'w'->if (!state=1) then bestPlay ligneRes_player;if !state=1 then actual_player:=(!actual_player + 1) mod 2;loop()
        |_-> loop ()
    else
        new_x:=Some(event.mouse_x);
        new_y:=Some(event.mouse_y);
        flush stdout;
    loop ()  (* Appel récursif pour attendre et traiter les événements *)

  in try loop () with Quit-> close_graph ();;
