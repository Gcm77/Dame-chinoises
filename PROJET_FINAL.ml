 (* PROJET INF201 *) 

(* LE PLATEAU ET LES COORDONNEES DE BASES *)

type dimension = int;; (*restreint aux entiers strictement positifs*)

type case = int * int * int;; (*restreint au triplet tels (i,j,k) tels que i+j+k=0*)
type vecteur = int * int * int;; (*restreint au triplet tels (i,j,k) tels que i+j+k=0*)

type couleur = Vert | Jaune | Rouge | Noir | Bleu | Marron (*Les couleurs des joueurs*)
             | Libre 
             | Code of string (*une chaine restreinte a 3 caracteres*);;


type case_coloree = case * couleur;;

type configuration = case_coloree list * couleur list * dimension;; (*sans case libre*)
          
type coup = Du of case * case | Sm of case list;;

let indice_valide (x:int) (dim:dimension) : bool =
  x >= -2*dim && x<= 2*dim;;

let est_case ((i,j,k):case):bool=
  (i+j+k=0);;

(*let associe (a:'a) (l:('a*'b) list) (defaut:'b):'b = defaut*);;
let associe (a:'a) (l:('a * 'b) list) (defaut:'b) : 'b =
  match List.assoc_opt a l with
  | Some b -> b
  | None -> defaut;;

(*A MODIFIER en Q2*)
let est_dans_losange ((i, j, k) : case)  (dim:dimension): bool =true;;           

(*A MODIFIER en Q3*)
let est_dans_etoile ((i, j, k) : case) (dim:dimension) : bool = true;;


(*AFFICHAGE (fonctionne si les fonctions au dessus sont remplies)*)
(*transfo transforme des coordonnees cartesiennes (x,y) en coordonnees de case (i,j,k)*)
let transfo x y = (y, (x-y)/2,(-x-y)/2);;

let couleur2string (coul:couleur):string =
  match coul with
  | Libre -> " . "
  | Code s -> s  
  | Vert -> " V "
  | Jaune -> " J "
  | Rouge -> " R "
  | Noir -> " N "
  | Bleu -> " B "
  | Marron -> " M ";;

let rec affiche_ligne (n:int) (m:int) (config:configuration) : string =
  let (lcc,_,dim)=config in
  if m = (4 * dim) + 1 then " " (*fin de ligne*)
  else
    let c = transfo m n in
    if not ((n+m) mod 2 = 0) || not (est_dans_etoile c dim) then (*ceci est une inter-case (case inutile d'un damier) ou hors de l'etoile*)
      "   "^ affiche_ligne n (m + 1) config
    else (*ceci est une case ou bien en dehors du plateau*)
      (couleur2string (associe c lcc Libre)) ^ affiche_ligne n (m + 1) config;;


let affiche (config:configuration):unit =

  let (_,_,dim)=config in
  let rec affiche_aux n =
    if n = - 2 * dim - 1 then ()
    else
      begin
        print_endline (affiche_ligne n (-4*dim-1) config);
        print_endline "\n";
        affiche_aux (n - 1)
      end
  in
  affiche_aux (2*dim+1);;

let conf_1=([((0,0,0),Jaune)],[Jaune],2);;
affiche conf_1;;
let conf_reggae=([((0,-1,1),Vert);((0,0,0),Jaune);((0,1,-1),Rouge)],[Vert;Jaune;Rouge],1);;
affiche conf_reggae;;
let conf_vide=([],[],2);;
affiche conf_vide;;


(*A essayer apres avoir fait remplir_init
affiche (remplir_init [Code "Ali";Code "Bob";Code "Jim"] 3);;
*)


(*Question n°1*)
(* 1) i<−dim: ce sont les cases situées à gauche de l'axe vertical du centre du plateau.*)
(* 2) i>dim:  Les cases situées à droite de l'axe vertical du centre du plateau.*)
(* 3)j<−dimLes cases situées en dessous de l'axe horizontal du centre du plateau.*)
(* 4) (i,j,k)=(2dim,−dim,−dim)  La case située à l'extrémité supérieure droite du plateau.*)
(* 5) (i,j,k)=(−dim−1,1,dim) Une case particulière située dans la partie inférieure gauche du plateau*)
(* 6) i≥−dim∧j≥−dim∧k≥−dim :Toutes les cases situées à l'intérieur du cube dont un coin est à
  l'origine (0, 0, 0) et l'autre coin est à l'extrémité du plateau (-dim, dim, dim). Cela inclut tout le plateau de jeu.*)




(*Question n°2*)
(*(abs(i)≤dim)et(abs(j)≤dim)et(i+j=0) booléen *)

let est_dans_losange ((i, j, k): case) (dim: dimension) : bool =
  (-2*dim<=i) && (i<= 2*dim) && (-dim<=j) && (j<=dim) && (-dim<= k) && (k<=dim) ;;


(*Spécification :
Profil : case -> dimension -> bool
Sémantique : Vérifie si une case appartient au losange défini par la dimension.
Exemple : est_dans_losange (1, -1, 0) 2 = true
        est_dans_losange (3, 0, -3) 2 = false*)




(*Question n°3*)
(*il faut définir dim avant ((-dim<=i<=2dim)&&(-dim<=j<=2dim)&&(-dim<=k<=2dim))||((-2dim<=i<=dim)&&(-2dim<=i<=dim)&&(-2dim<=i<=dim))*)
let est_dans_etoile ((i, j, k) : case) (dim:dimension) : bool =
  ((-dim<=i&&i<=(2*dim))&&(-dim<=j&&j<=(2*dim))&&(-dim<=k&&k<=(2*dim)))||(((-(2*dim))<=i&&i<=dim)&&((-(2*dim))<=j&&j<=dim)&&((-(2*dim))<=k&&k<=dim));;


let rec affiche_ligne (n:int) (m:int) (config:configuration) : string =
  let (lcc,_,dim)=config in
  if m = (4 * dim) + 1 then " " (*fin de ligne*)
  else
    let c = transfo m n in
    if not ((n+m) mod 2 = 0) || not (est_dans_etoile c dim) then (*ceci est une inter-case (case inutile d'un damier) ou hors de l'etoile*)
      "   "^ affiche_ligne n (m + 1) config
    else (*ceci est une case ou bien en dehors du plateau*)
      (couleur2string (associe c lcc Libre)) ^ affiche_ligne n (m + 1) config;;


let affiche (config:configuration):unit =
  let (_,_,dim)=config in
  let rec affiche_aux n =
    if n = - 2 * dim - 1 then ()
    else
      begin
        print_endline (affiche_ligne n (-4*dim-1) config);
        print_endline "\n";
        affiche_aux (n - 1)
      end
  in
  affiche_aux (2*dim+1);;


(*Question n°4*)
let tourne ((x, y, z): case): case =
  (-z, -x, -y);;

let rec tourne_case (m: int) ((i, j, k):case) : case =
  if m = 0 then (i, j, k)
  else
    let rotated_case = tourne_case (m - 1) (tourne (i, j, k)) in
    rotated_case;;


(*Spécification :
  Profil : case -> case
  Sémantique : Effectue une rotation de 180 degrés autour de l'axe vertical.
  Exemple : tourne (1, 2, -3) = (-3, -1, -2)
             tourne (0, 0, 0) = (0, 0, 0)*)




(*Question n°5*) 
type vecteur = case ;;
let translate (c:case) (v:vecteur) : case =
  let (i1, j1, k1) = c in
  let (i2, j2, k2) = v in
  (i1 + i2, j1 + j2, k1 + k2);;


(*Spécification :
Profil : case -> vecteur -> case
Sémantique : Translate une case par un vecteur.
Exemple : translate (1, 2, -3) (0, 1, -1) = (1, 3, -4)
          translate (0, 0, 0) (-2, 1, 1) = (-2, 1, 1)*)


(*Question n°6*)
let diff_case ((x1, y1, z1): case) ((x2, y2, z2): case) : vecteur =
  (x1 - x2, y1 - y2, z1 - z2);;


(*Spécification :
  Profil : case -> case -> vecteur
  Sémantique : Calcule le vecteur de différence entre deux cases.
  Exemple : diff_case (1, 2, -3) (3, 0, -3) = (-2, 2, 0)
             diff_case (0, 0, 0) (2, -1, 1) = (-2, 1, -1)*)


(* PREPARATION DES COUPS SIMPLES : DEPLACEMENT UNITAIRE *) 


(*Question n°7*)
let sont_case_voisines (a: case) (b: case) : bool = 
  let (x1,y1,z1) = a in 
  let (x2,y2,z2) = b in 
  let c = (abs(x1-x2),abs(y1-y2),abs(z1-z2)) in 
  let (x3,y3,z3) = c in if x3 = 1 && y3 = 1 && z3 = 0 then true else if x3 = 1 && z3 = 1 && y3 = 0 then true else if y3 = 1 && z3 = 1 && x3 = 0 then true else false ;;
sont_case_voisines (1,0,-1) (1,1,-2) ;;


(*Spécification :
  Profil : case -> case -> bool
  Sémantique : Vérifie si deux cases sont voisines sur le plateau.
  Exemple : sont_case_voisines (1, 0, -1) (1, 1, -2) = true
             sont_case_voisines (0, 0, 0) (3, 0, -3) = false*)




(*Question 8*)
(*
   Spécification :
   Profil : case -> case -> case
   Sémantique : cacul_pivot c1 c2 est la case c3 qui se trouve au milieu de c1 et c2 si un milieu existe et
si c1 et c2 sont alignés (au moins une de leurs coordinées égale), sinon calcul_pivot c1 c3 est None
   Exemples :
   (1) calcul_pivot (0,0,0) (0,2,2) = 0,1,1
(2) calcul_pivot (3,0,3) (-3,0,-3) = 0,0,0
(3) calcul_pivot (3,0,3) (-3,1,-3) = None
(4) calcul_pivot (0,0,0) (1,1,0) = None

Réalisation :
Algorithme :
On calcule si la différence de chaque coordonée des cases est paire (parce que sinon un mileu ne pourrait pas exister),
en suite on vérifie qu'il existe une coordonée aligné entre les deux cases, sinon on renvoie None,
puis si oui on vérifie que la différence entre les deux autres coordonnées des cases est paire, sinon on revoie None,
puis finalement si oui on retourne une case qui consiste de la coordonnée alignée, et des mileux des deux autres coordonnées.

Implémentation :
*)
                                         
let calcul_pivot (c1:case)(c2:case):case option =
  let i1,j1,k1 = c1 in
  let i2,j2,k2 = c2 in
  let di_even = ((i1-i2) mod 2) = 0 in
  let dj_even = ((j1-j2) mod 2) = 0 in
  let dk_even = ((k1-k2) mod 2) = 0 in
  if (i1=i2) then
    if (not dj_even || not dk_even) then None
    else Some (i1,(j1+j2)/2,(k1+k2)/2)
  else if (j1=j2) then
    if (not dk_even || not di_even) then None
    else Some ((i1+i2)/2,j1,(k1+k2)/2)
  else if (k1=k2) then
    if (not di_even || not dj_even) then None
    else Some ((i1+i2)/2,(j1+j2)/2,k1)
  else
    None;; 
(* val calcul_pivot : case -> case -> case option = <fun> *)

calcul_pivot (0,2,-2) (0,-2,2) ;; (* - : case option = Some (0, 0, 0) *)
calcul_pivot (2,0,-2) (0,0,0) ;; (*  - : case option = Some (1, 0, -1) *)
calcul_pivot (0,3,-2) (2,3,0) ;; (*  - : case option = Some (1, 3, -1) *)
calcul_pivot (0,3,-2) (2,4,0) ;; (*  - : case option = None *)
calcul_pivot (0,3,-2) (3,3,0) ;; (*  - : case option = None *)

(*Question 9*)
(*
   Spécification :
   Profil : case -> case -> vecteur*int
   Sémantique : vec_et_dist c1 c2 est le vecteur de déplacement v des deux cases, associé à la distance entre c1 et c2.
   Exemples :
   (1) vec_et_dist (0,4,-4) (0,0,0) = (0,1,-1), 4
(2) vec_et_dist (0,0,0) (3,0,-3) = (1,0,-1), 3
(3) vec_et_dist (3,-6,3) (3,-4,2) = (0, -1, 1), 1 - qui est faux car les cases ne sont pas alignées
(4) vec_et_dist (3,1,3) (3,1,3) = (0,0,0), 0

Réalisation :
Algorithme :
On calcule la distance entre chaque coordonnée de la première case et son équivalent de la deuxième case,
puis en servissant de cette valeur on calcule la distance unitaire entre chaque coordonnée et son équivalent,
puis finalement on retourne ces valeurs unitaires en un seul vectuer, associé à la distance entre les deux cases,
qui est calculée par la somme des valeurs absolus des trois distances, divisée par 2.

Implémentation :
*)
                                 
let vec_et_dist (c1:case)(c2:case):(vecteur*int) =
  let i1,j1,k1 = c1 in
  let i2,j2,k2 = c2 in
  let di = i1-i2 in
  let dj = j1-j2 in
  let dk = k1-k2 in
  let di_unitaire = if di!=0 then di/abs(di) else 0 in
  let dj_unitaire = if dj!=0 then dj/abs(dj) else 0 in
  let dk_unitaire = if dk!=0 then dk/abs(dk) else 0 in
  (di_unitaire,dj_unitaire,dk_unitaire),((abs(di)+abs(dj)+abs(dk))/2);; 
(*val vec_et_dist : case -> case -> vecteur * int = <fun>*)

calcul_pivot (0,2,-2) (0,0,0) ;; (* - : case option = Some (0, 1, -1) *)
vec_et_dist (0,2,-2) (0,0,0) ;; (* - : vecteur * int = ((0, 1, -1), 2) *)
                    
calcul_pivot (0,0,0) (2,0,-2) ;; (* - : case option = Some (1, 0, -1) *)
vec_et_dist (0,0,0) (2,0,-2) ;; (* - : vecteur * int = ((-1, 0, 1), 2) *)
                    
calcul_pivot (0,2,-2) (0,-2,2) ;; (* - : case option = Some (0, 0, 0) *)
vec_et_dist (0,2,-2) (0,-2,2) ;; (* - : vecteur * int = ((0, 1, -1), 4) *)
                    
calcul_pivot (2,0,-2) (0,0,0) ;; (* - : case option = Some (1, 0, -1) *)
vec_et_dist (2,0,-2) (0,0,0) ;; (* - : vecteur * int = ((1, 0, -1), 2) *)
                    
calcul_pivot (0,3,-3) (2,3,-5) ;; (* - : case option = Some (1, 3, -4) *)
vec_et_dist (0,3,-3) (2,3,-5) ;; (* - : vecteur * int = ((-1, 0, 1), 2) *)
                    
calcul_pivot (3,-6,3) (3,-4,1) ;; (* - : case option = Some (3, -5, 2) *)
vec_et_dist (3,-6,3) (3,-4,1) ;; (* - : vecteur * int = ((0, -1, 1), 2) *) 
  
(*il n'existe pas de pivot entre ces des cases => le résultat de vec_et_dist est faux*)
calcul_pivot (3,-6,3) (3,-4,2) ;; (* - : case option = None *)
vec_et_dist (3,-6,3) (3,-4,2) ;; (* - : vecteur * int = ((0, -1, 1), 1) *)
  
(*on calcule le vecteur et la distance entre un seul point => le résultat de vec_et_dist est faux*)
vec_et_dist (3,-6,3) (3,-6,3) ;; (* - : vecteur * int = ((0, 0, 0), 0) *);;

(* CONFIGURATION INITIALE ET ROTATION DU PLATEAU *)

(*10*)
(*équations récursives:
  tourner_list[]=[]
  tourner_list[a,b]=[b,a] *)


let rec tourner_list (l:'a list):'a list=
  match l with
  |[]->[]
  |a::b->b @ [a];;


let a=["Vert";"Jaune";"Rouge"];;
tourner_list a;; 
(*
  tourner_list a ;;
  - : string list = ["Jaune"; "Rouge"; "Vert"]*);;


(*équations récursives:
  der_liste [a]=a
  der_liste [a,b]= der_liste b
*)

let rec der_liste (l:'a list):'a=
  match l with 
  |[]->failwith " liste vide"
  |a::[]->a
  |a::b-> der_liste b;;

der_liste a;;
(*- : string = "Rouge"*)
                            
(*Q11*)


(*équations récursives
  remplir_segment 1 (i,j,k)=[(i,j,k)]
  remplir_segment x (i,j,k)=[(i,j,k)]@(remplir_segment (x-1) (i,j+1,k-1))
*)
let rec remplir_segment (m:int) ((i,j,k):case):case list=
  match m,(i,j,k) with
  |1,(i,j,k)->[(i,j,k)]
  |x,(a1,a2,a3)->[(a1,a2,a3)]@(remplir_segment (x-1) (a1,a2+1,a3-1));;

remplir_segment 3 (-4,1,3);;
(*- : case list = [(-4, 1, 3); (-4, 2, 2); (-4, 3, 1)]*)

remplir_segment 3 (-2,1,5) ;;
(*- : case list = [(-2, 1, 5); (-2, 2, 4); (-2, 3, 3)]*)

(*Q12*)
(*équations récursives
  remplir_triangle_bas 1 (i,j,k)= remplir_segment 1 (i,j,k)
  remplir_triangle_bas x (i,j,k)=(remplir_segment x (i,j,k))@(remplir_triangle_bas (x-1) (i-1,j+1,k))
*)


let rec remplir_triangle_bas (m:int) ((i,j,k):case):case list=
  match m,(i,j,k) with
  |1,(i,j,k)->remplir_segment 1 (i,j,k)
  |x,(i,j,k)->(remplir_segment x (i,j,k))@(remplir_triangle_bas (x-1) (i-1,j+1,k));;

remplir_triangle_bas 3 (-4,1,3);;
(*- : case list =
[(-4, 1, 3); (-4, 2, 2); (-4, 3, 1); (-5, 2, 3); (-5, 3, 2); (-6, 3, 3)]
*)

remplir_triangle_bas 2 (2,4,-6) ;;
(*- : case list = [(2, 4, -6); (2, 5, -7); (1, 5, -6)]*)

(*Q13*)
(*équations récursives:
  remplir_triangle_haut 1 (i,j,k)=remplir_segment 1 (i,j,k)
  remplir_triangle_haut x (i,j,k)=(remplir_segment x (i,j,k))@(remplir_triangle_bas (x-1) (i+1,j,k-1))*)
let rec remplir_triangle_haut (m:int) ((i,j,k):case):case list=
  match m,(i,j,k) with
  |1,(i,j,k)->remplir_segment 1 (i,j,k)
  |x,(i,j,k)->(remplir_segment x (i,j,k))@(remplir_triangle_haut (x-1) (i+1,j,k-1));;

remplir_triangle_haut 3 (-3,4,-1);;
(*- : case list =
[(-3, 4, -1); (-3, 5, -2); (-3, 6, -3); (-2, 4, -2); (-2, 5, -3);
 (-1, 4, -3)] *)

remplir_triangle_haut 2 (5,1,3);;
(*- : case list = [(5, 1, 3); (5, 2, 2); (6, 1, 2)]*)

(*Q14*)
(*
  Equations récursives:
  colorie c []=[]
colorie c (t::r)=(t,c)::(colorie c r) 
*)
let rec colorie (c:couleur) (case:case list):case_coloree list=
  match case with
  |[]->[]
  |t::r->(t,c)::(colorie c r);;


colorie Vert [(-2, 1, 1); (0, 0, 0); (1, -1, 0); (2, -1, -1)];;
(*- : case_coloree list =
[((-2, 1, 1), Vert); ((0, 0, 0), Vert); ((1, -1, 0), Vert);
 ((2, -1, -1), Vert)]*)


colorie Rouge [(-3, 4, -1); (-3, 5, -2); (-3, 6, -3); (-2, 4, -2); (-2, 5, -3); (-1, 4, -3)];;
(*- : case_coloree list =
[((-3, 4, -1), Rouge); ((-3, 5, -2), Rouge); ((-3, 6, -3), Rouge);
 ((-2, 4, -2), Rouge); ((-2, 5, -3), Rouge); ((-1, 4, -3), Rouge)]*)


(*Q15*)

(*
Profil tourner_case_couleur: int->case_coloree list->case_coloree list
Sémantique: (tourner_case_couleur a b) est la case_coloree list b mais dont chaque case à subi a rotation
*)
  (*
  Equations récursives:
  tourner_case_couleur [] = []
  tourner_case_couleur ((coordonnees, couleur)::reste) = (nouvelles_coordonnees, couleur) :: tourner_case_couleur reste
*)
let rec tourner_case_couleur (nombre_rotations: int) (cases: case_coloree list) : case_coloree list =
  match cases with
  | [] -> [] (* cas de base pour une liste vide *)
  | (coordonnees, couleur)::reste ->
      let rec tourner_n_fois coord n =
        if n = 0 then coord
        else tourner_n_fois (tourne coord) (n - 1)
      in
      let nouvelles_coordonnees = tourner_n_fois coordonnees nombre_rotations in
      (nouvelles_coordonnees, couleur) :: tourner_case_couleur nombre_rotations reste;;


tourner_case_couleur 3 [((-4, 1, 3), Bleu); ((-4, 2, 2), Bleu); ((-4, 3, 1), Bleu); ((-5, 2, 3), Bleu); ((-5, 3, 2), Bleu); ((-6, 3, 3), Bleu)]  ;;
(*[((4, -1, -3), Bleu); ((4, -2, -2), Bleu); ((4, -3, -1), Bleu);((5, -2, -3), Bleu); ((5, -3, -2), Bleu); ((6, -3, -3), Bleu)]*)

tourner_case_couleur 3 [((-2, 5, 1), Rouge); ((-2, 6, 2), Rouge); ((-2, 7, 3), Rouge); ((-3, 6, 1), Rouge); ((-3, 7, 2), Rouge); ((-4, 7, 3), Rouge)];;
(*- : case_coloree list =
 [((2, -5, -1), Rouge); ((2, -6, -2), Rouge); ((2, -7, -3), Rouge);
  ((3, -6, -1), Rouge); ((3, -7, -2), Rouge); ((4, -7, -3), Rouge)]*)


(*
Profil: configuration->configuration
Sémantique: (tourner_config a) est la configuration a ou chaque case a subi une rotation et la liste des couleurs a subi aussi une rotation
*)

let tourner_config (conf:configuration):configuration=
  let (a,b,c)=conf in
  let liste_couleur=tourner_list b in
  let nbjoueur=(List.length b) in
  let case_couleur=(tourner_case_couleur (6/nbjoueur) a) in
  (case_couleur,liste_couleur,c);;

tourner_config([((-1, 0, 1), Rouge); ((0, 1, -1), Vert); ((1, -1, 0), Bleu)],[Rouge; Vert; Bleu],3) ;;
(*- : configuration =
 ([((1, 0, -1), Rouge); ((0, -1, 1), Vert); ((-1, 1, 0), Bleu)],
  [Vert; Bleu; Rouge], 3)*)
tourner_config([((-2, 1, 1), Jaune); ((-1, 2, -1), Rouge); ((1, -2, 1), Jaune)],[Jaune; Rouge],3 ) ;;
(*- : configuration =
 ([((1, 1, -2), Jaune); ((2, -1, -1), Rouge); ((-2, 1, 1), Jaune)],
  [Rouge; Jaune], 3)*)


(*Q16*)

(*
Profil base : couleur list->dimension->int->case_coloree list
Sémantique: (base a b c) est une case_coloree list qui donne la configuration de base au début du jeu pour en fonction
            des couleurs , du nombre de joueur et de la dimension du plateau
*)

(*équations récursives:
  base [r] 1 nb = colorie r (remplir_triangle_bas 1 (-2,1,1))
  base (t::r) dim nb = (tourner_case_couleur nb (colorie t (remplir_triangle_bas dim (-2 + nb, 1, dim - nb)))) @ (base r dim nb)
*) 

let rec base (l:couleur list) (dim:dimension) (nb:int):case_coloree list= 
  match l,dim with
  |r::[],1->colorie r (remplir_triangle_bas 1 (-2,1,1))
  |r::[],2->colorie r (remplir_triangle_bas 2 (-3,1,2))
  |r::[],3->colorie r (remplir_triangle_bas 3 (-4,1,3)) 
  |t::r,1->let tourner1=(colorie t (remplir_triangle_bas 1 (-2,1,1)))in
      (tourner_case_couleur nb tourner1 )@(base r 1 nb)
  |t::r,2->let tourner2=(colorie t (remplir_triangle_bas 2 (-3,1,2))) in 
      (tourner_case_couleur nb tourner2)@(base r 2 nb)
  |t::r,3->let tourner3=(colorie t (remplir_triangle_bas 3 (-4,1,3))) in
      (tourner_case_couleur nb tourner3 )@(base r 3 nb);;

base [Vert;Jaune] 2 3;;
(*[((3, -1, -2), Vert); ((3, -2, -1), Vert); ((4, -2, -2), Vert);((-3, 1, 2), Jaune); ((-3, 2, 1), Jaune); ((-4, 2, 2), Jaune)] *) 


(*
Profil tourner_couleur:case_coloree list (non vide) ->int->case_coloree list
Sémantique: (tourner_couleur a b) est la liste a avec les b premiers éléments qui ont fait une rotation.


Equations récursives:
tourner_couleur ((x,y,z),b)::r 1=((-z,-x,-y),b)::r
tourner_couleur ((x,y,z),b)::r a=((-z,-x,-y),b)::(tourner_couleur r (a-1))
*)

let rec tourner_couleur (ccl:case_coloree list) (nb:int):case_coloree list= (* tourner_couleur ccl n renvois la liste de case colorée ccl apres n 1/6 de tours *)
  match ccl,nb with
  |((x,y,z),b)::r,1->((-z,-x,-y),b)::r
  |((x,y,z),b)::r,a->((-z,-x,-y),b)::(tourner_couleur r (a-1));;

tourner_couleur [((4,2,8),Rouge);((18,5,7),Vert)] 1;;
(*- : case_coloree list = [((-8, -4, -2), Rouge); ((18, 5, 7), Vert)]*)

tourner_couleur  [((12,4,96),Bleu);((14,5,8),Jaune);((5,1,3),Rouge)] 2;;
(*- : case_coloree list =
[((-96, -12, -4), Bleu); ((-8, -14, -5), Jaune); ((5, 1, 3), Rouge)]*)
  


(*
Profil remplir_init: couleur list->dimension->configuration
Sémantique: (remplir_init a b) est la configuration initiale avec de dimension b et avec les couleurs présents dans a.
*)
let remplir_init (liste_joueur:couleur list) (dim:dimension) : configuration = (* remplir_init l 3 renvois la confniguration initiale d'un plateau de dimension 3 pour les joueurs de la liste l *) 
  if (List.length liste_joueur) = 1 then
    ((base (tourner_list liste_joueur) dim 0), liste_joueur, dim)
  else if (List.length liste_joueur) = 2 then
    ((base (tourner_list liste_joueur) dim 3), liste_joueur, dim)
  else if (List.length liste_joueur) = 3 then
    let a1 = base (tourner_list liste_joueur) dim 2 in
    let a2= (tourner_couleur a1 6) in
    ((tourner_couleur a2 6), liste_joueur, dim)
  else if (List.length liste_joueur) = 6 then
    ((base (tourner_list liste_joueur) dim 1), liste_joueur, dim)
  else
    failwith "Nombre de joueurs invalide";;



remplir_init [Rouge;Bleu] 3;;
(*
- : configuration =
([((4, -1, -3), Bleu); ((4, -2, -2), Bleu); ((4, -3, -1), Bleu);
  ((5, -2, -3), Bleu); ((5, -3, -2), Bleu); ((6, -3, -3), Bleu);
  ((-4, 1, 3), Rouge); ((-4, 2, 2), Rouge); ((-4, 3, 1), Rouge);
  ((-5, 2, 3), Rouge); ((-5, 3, 2), Rouge); ((-6, 3, 3), Rouge)],
 [Rouge; Bleu], 3)
 *)

remplir_init [Vert;Jaune;Rouge] 3 ;;
(*
- : configuration =
([((3, -4, 1), Rouge); ((2, -4, 2), Rouge); ((1, -4, 3), Rouge);
  ((3, -5, 2), Rouge); ((2, -5, 3), Rouge); ((3, -6, 3), Rouge);
  ((1, 3, -4), Jaune); ((2, 2, -4), Jaune); ((3, 1, -4), Jaune);
  ((2, 3, -5), Jaune); ((3, 2, -5), Jaune); ((3, 3, -6), Jaune);
  ((-4, 1, 3), Vert); ((-4, 2, 2), Vert); ((-4, 3, 1), Vert);
  ((-5, 2, 3), Vert); ((-5, 3, 2), Vert); ((-6, 3, 3), Vert)],
 [Vert; Jaune; Rouge], 3)
 
 *) 

(*Recherche et suppression de case dans une configuration*)

(*Q17*)

(*J'ai refais la fonction associe , qui nous etait donnés dans le fichier rendu mais qui avait une mauvaise
Implémentation*)


let quelle_couleur (a:case) (c:configuration):couleur= (*  quelle_couleur c conf renvois la couleur de la case c dans la configuration conf , Libre si elle n'a pas de pion *) 
  let (x1,x2,x3)=c in 
  associe a x1 Libre;;

quelle_couleur (5,4,1) ([((4,8,9),Jaune);((7,4,6),Rouge);((5,4,1),Vert)],[Rouge;Vert;Jaune],3) ;;
(*- : couleur = Vert*)
quelle_couleur (5,7,1) ([((4,8,9),Jaune);((7,4,6),Rouge);((5,4,1),Vert)],[Rouge;Vert;Jaune],3) ;;
(*- : couleur = Libre*)
quelle_couleur (5,4,1) ([((4,8,9),Jaune);((7,4,6),Rouge);((5,4,1),Bleu)],[Rouge;Vert;Jaune],3) ;;
(*- : couleur = Bleu*)

(*Q18*)
(*
Profil supprime_dans_couleur :case_coloree list -> case->case_coloree_list
Sémantique:(supprime_dans_couleur cl c) renvois la liste de cases colorées cl sans la case c qui devient donc libre 
*)

(*Equations récursives:
supprime_dans_couleur t::r ()=conf
supprime_dans_couleur [] case= []
supprime_dans_couleur (a,b)::r case= supprime_dans_couleur r , si a=case
(a,b)::(supprime_dans_couleur r) , si a!=case
*)

let rec supprime_dans_couleur (c:case_coloree list) (case:case):case_coloree list=
  match c with

  |[]->[]
  |(a,b)::r->if a=case then supprime_dans_couleur r case else (a,b)::(supprime_dans_couleur r case);;

supprime_dans_couleur [((-1, 0, 1), Rouge); ((0, 1, -1), Vert); ((1, -1, 0), Bleu)] (0,1,-1) ;;
(*- : case_coloree list = [((-1, 0, 1), Rouge); ((1, -1, 0), Bleu)]*)

supprime_dans_couleur [((-2, 1, 1), Jaune); ((-1, 2, -1), Jaune); ((1, -2, 1), Jaune)] (1,-2,1) ;;
(*- : case_coloree list = [((-2, 1, 1), Jaune); ((-1, 2, -1), Jaune)]*)

(*
Profil supprime_dans_config: configuration->case->configuration
Sémantique: (supprime_dans_config conf a) est la configiguration conf où la case a , a été supprimé
*)

let supprime_dans_config (conf:configuration) (case:case):configuration= (*  supprime_dans_configuration conf c renvois la configuration conf sans la case colore c qui devient donc une case libre *)
  let (a,b,c)=conf in
  ((supprime_dans_couleur a case),b,c);;

supprime_dans_config ([((1,2,3),Jaune);((7,4,6),Rouge);((0,5,2),Bleu)],[Rouge;Vert;Jaune],3) (7,4,6) ;;
(*- : configuration =
 ([((1, 2, 3), Jaune); ((0, 5, 2), Bleu)], [Rouge; Vert; Jaune], 3)*)
supprime_dans_config ([((4,2,6),Marron);((3,0,2),Vert);((2,4,1),Bleu)],[Rouge;Vert;Jaune],3) (2,5,2) ;;
(*- : configuration =
([((4, 2, 6), Marron); ((3, 0, 2), Vert); ((2, 4, 1), Bleu)],[Rouge; Vert; Jaune], 3)*)
supprime_dans_config ([((4,6,2),Rouge);((-4,2,-2),Bleu);((5,1,2),Vert)],[Rouge;Vert;Jaune],3) (-4,2,-2) ;;
(*- : configuration =
([((4, 6, 2), Rouge); ((5, 1, 2), Vert)], [Rouge; Vert; Jaune], 3)*)

(* JOUER UN COUP  UNITAIRE *)

(*Q19*)
(*
Profil est_coup_valide: conf->coup->B
Sémantique: (est_coup_valide conf c) dit en fonction de la configuration donné si le coup unitaire est possible ou pas selon les règles du jeu
          . Ne prends en compte les sauts multiples.
*)

(*
Equations récursives: 
est_coup_valide (_) (Sm(_))= failwith "Sauts multiples non implémenter"
est_coup_valide(_) (Du(c1,c2)) = false
est_coup_valide (((a,b)::r),(t::y),x) (Du(c1,c2))= ((sont_case_voisines c1 c2)&&((quelle_couleur c1 (((a,b)::r),(t::y),x))=t)&&((quelle_couleur c2 (((a,b)::r),(t::y),x) )=Libre)&&(est_dans_losange c2 x)))|| (est_coup_valide (r,(t::y),x) (Du(c1,c2)))
*)

(*

  Nous avons un "pattern_matching is not exhaustive" car nous prenons pas en compte quand le coup est un saut multiple
cependant il est donne en énoncé que nous ne devons pas prendre en compte ce scénario.

                                                                                     *)
let rec est_coup_valide (conf:configuration) (c:coup):bool= 
  match conf,c with
  |([],_,_),(Sm(_))->failwith "Sauts multiples non implémenter"
  |([],_,_),(Du(c1,c2))->false
  |(((a,b)::r),(t::y),x),(Du(c1,c2))->((sont_case_voisines c1 c2)&&((quelle_couleur c1 conf)=t)&&((quelle_couleur c2 conf)=Libre)&&(est_dans_losange c2 x))|| (est_coup_valide (r,(t::y),x) (Du(c1,c2)));; 

  
est_coup_valide ([((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (Du((-1,0,1),(-1,1,0)));;
(*- : bool = true*)
est_coup_valide ([((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (Du((-1,0,1),(-1,4,0)));;
(*- : bool = false*)

(*Q20*)
(*

  Nous avons un "pattern_matching is not exhaustive" car nous prenons pas ne compte quand le coup est un saut multiple
  mais dans cette question nous devons utiliser la fonction est_coup_valide de la question 19 qui ne doit pas prendre en compte
  ce cas là.

*)

(*
Profil appliquer_coup: configuration->coup->configuration
Sémantique: (appliquer_coup conf c) renvoie la configuration conf ou le coup c a été jouer , ici on part du principe que le coup est valide
*)
(*Equations récursives:
   appliquer_coup ((a,b)::r,_,_) (Du(c1,c2))= |((c2,b)::r,_,_)   ,si a=c1 
                                              |applique_changement (r,_,_) (Du(c1,c2))   ,si a!=c1
*)

(*La fonction applique_changement n'est appelé que si le coup est valide , donc que c1 est dans la configuration fournis en
  argument, ainsi le cas de base est certains*)

let rec appliquer_coup (conf:configuration) (c:coup):configuration= (*  appliquer_coup conf c renvois la configuration conf apres applqiuation du coup c  *)
  match conf,c with 
  |(((a,b)::r),(t::y),x),(Du(c1,c2))-> if a=c1 then (((c2,b)::r),(t::y),x) else (appliquer_coup (r@[(a,b)],(t::y),x) (Du(c1,c2)));; 

appliquer_coup([((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (Du((-1,0,1),(-1,1,0))) ;;
(*- : configuration =
 ([((-1, 1, 0), Vert); ((7, 4, 6), Rouge); ((5, 4, 1), Jaune)],
  [Vert; Rouge; Jaune], 3)*)
appliquer_coup([((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (Du((-1,0,1),(-1,4,0))) ;;
(*Exception: (Failure "Coup Invalide")*)

(*Q21*)


  (* IMPLEMENTATION DE LA FONCTION mettre_a_jour_configuration *) ;; 


(*
Les équations récursives et les exemples pour cette fonction sont donnés dans la question précédente , c'est à dire la question 20
*)
(*
Profil applique_changement_bis: configuration->coup->configuration
Sémantique: (applique_changement_bis conf c) est la configuration conf ou le coup c a été joué
*)
let rec applique_changement_bis (conf:configuration) (c:coup):configuration=
  match conf,c with 
  |(((a,b)::r),(t::y),x),(Du(c1,c2))-> if a=c1 then (((c2,b)::r),(t::y),x) else (applique_changement_bis (r@[(a,b)],(t::y),x) (Du(c1,c2)));; 

applique_changement_bis ([((1, 2, -3), Rouge); ((3, -1, -2), Vert); ((-1, 4, -3), Bleu)], [Rouge; Vert; Bleu], 3) (Du((1, 2, -3),(3,-1,-2))) ;;
(*- : configuration =
 ([((3, -1, -2), Rouge); ((3, -1, -2), Vert); ((-1, 4, -3), Bleu)],
  [Rouge; Vert; Bleu], 3)*)
applique_changement_bis ([((1, -2, 1), Jaune); ((-3, 2, 1), Rouge); ((-1, 3, -2), Bleu)], [Jaune; Rouge; Bleu], 3) (Du((-3, 2, 1), (1,1,1))) ;;
(*- : configuration =
 ([((1, 1, 1), Rouge); ((-1, 3, -2), Bleu); ((1, -2, 1), Jaune)],
  [Jaune; Rouge; Bleu], 3)*)


(*
Profil messages_voisines: string->configuration->coup->string
Sémantique: (message_voisines a b (Du(c1,c2)) verifie si c1 et c2 sont voisines , si oui elle renvoie a sinon elle renvoie a concaténer avec un messages d'erreurs
*)
let message_voisines (message:string) (conf:configuration) ((Du(c1,c2)):coup):string=
  if ((sont_case_voisines c1 c2)=false) then 
    let message=message^"Ce deplacement n'est pas autorise car les cases ne sont pas voisines." in
    message
  else
    message;;

(*
Profil messages_couleur_c1: string->configuration->coup->string
Sémantique: (message_couleur_c1 a ((a,b)::r),(t::y),x) (Du(c1,c2)) verifie si c'est bien au tour du joueur de la couleur associé à c1 , si c'est le cas elle renvoie a 
           sinon elle renvoie a concatener avec un message d'erreur
*)
let message_couleur_c1 (message:string) ((((a,b)::r),(t::y),x):configuration) ((Du(c1,c2)):coup):string=
  if ((quelle_couleur c1 (((a,b)::r),(t::y),x))<>t) then 
    let message=message^"Ce n'est pas au tour de ce joueur de jouer." in
    message
  else
    message;;

(*
  Profil messages_couleur_c2: string->configuration->coup->string
   Sémantique: (message_couleur_c2 a ((a,b)::r),(t::y),x) (Du(c1,c2)) verifie si la case c2 est libre , si c'est le cas elle renvoie a 
   sinon elle renvoie a concatener avec un message d'erreur
*)
let message_couleur_c2 (message:string) (conf:configuration) ((Du(c1,c2)):coup):string=
  if ((quelle_couleur c2 conf)<>Libre) then 
    let message=message^"Cette case n'est pas Libre , un autre joueur occupe cette case." in
    message
  else
    message;;

(*On vérifie si la case où l'on veut effectuer le déplacement est dans le losange ,donc le terrain de jeu*)
(*
  Profil message_losange: string->configuration->coup->string
   Sémantique: (message_couleur_c1 a ((a,b)::r),(t::y),x) (Du(c1,c2)) verifie si c2 est bien dans le terrain de jeu , si c'est le cas elle renvoie a 
   sinon elle renvoie a concatener avec un message d'erreur
*)
let message_losange (message:string) ((((a,b)::r),(t::y),x):configuration) ((Du(c1,c2)):coup):string=
  if (est_dans_losange c2 x)=false then 
    let message=message^"Cette case n'est pas dans le losange ou il est autorise de jouer." in
    message
  else
    message;;

(*
Profil raison_erreur: configuration->coup(supposer non valide)->string
Sémantique: (raison_erreur conf c) renvoie un message précisant pourquoi le coup est non valide dans la configuration conf
*)
let raison_erreur (c:configuration) (coup:coup):string= 
  let message:string="" in
  let message=(message_voisines message c coup) in
  let message=(message_couleur_c1 message c coup) in
  let message=(message_couleur_c2 message c coup) in
  let message=(message_losange message c coup) in
  message;;


(*
Profil mettre_a_jour_configuration: configuration->coup->configuration
Sémantique:( mettre_a_jour_configuration conf c) verifie sur le coup c est valide dans la configuration c , si le coup est valide alors il l'applique, 
          sinon il renvoie une message d'erreur expliquant pourquoi le coup n'est pas valide.

*)
let mettre_a_jour_configuration (c:configuration) (coup:coup):configuration= (* mettre_a_jour_configuration renvois la configuration conf après application du coup c si celui-ci est valide ou un message précisant l'erreur sinon *) 
  let(Du(c1,c2))=coup in
  if (est_coup_valide c coup)=false then failwith(raison_erreur c coup)
  else
    appliquer_coup c coup ;;


mettre_a_jour_configuration([((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (Du((-1,0,1),(7,8,0))) ;;
(*Exception:
   (Failure
      "Ce deplacement n'est pas autorise car les cases ne sont pas voisines.Cette case n'est pas dans le losange ou il est autorise de jouer.")*)

mettre_a_jour_configuration([((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (Du((-1,0,1),(-1,4,0))) ;;
(*Exception:
   (Failure
      "Ce deplacement n'est pas autorise car les cases ne sont pas voisines.Cette case n'est pas dans le losange ou il est autorise de jouer.")*)



(* Q22 *)

(*
Spécification : est_libre_seg :
Profil : case->case->conf->bool
Sémantique : est_libre_seg c1 c2 conf revoie true si le segment entre les cases c1,c2 est libre dans la configuration conf, et false si ce n'est pas le cas
Exemples :
  1) est_libre_seg (0,0,0) (2,0,2) ([((0,0,0),Rouge);((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = true
  2) est_libre_seg (0,0,0) (1,0,1) ([((0,0,0),Rouge);((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = true
  3) est_libre_seg (0,0,0) (2,0,2) ([((0,0,0),Rouge);((1,0,1),Rouge);((2,0,2),Rouge);((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = false

Réalisation :
Algorithme :
On se sert de la fonction récursive est_libre_seg_bis pour effectuer ce travail.
est_libre_seg_bis parcourt toutes les cases dans un segment donné, et vérifie que chaque case et vide.
Elle arrive à parcourir tout ce segment, car on lui donne la première et case et la vec_et_dist entre cette case
et la case dernière comme entrée.
La fonction est_libre_seg ne fait qu'appeler est_libre_seg_bis sur la première case, la vec_et_dist entre
les 2 cases, et la configuration donnée
*)

(*Equations récursives:
   1) est_libre_seg_bis c_penultieme ((i,j,k),1) conf = true
   1) est_libre_seg_bis ci ((i,j,k),dx) conf = [(quelle_couleur ci conf)=Libre] && [est_libre_seg_bis ci ((i,j,k),dx-1) conf] ... où ci=(i1+i,j1+j,k1+k)
*) 

(*On suppose que c1 =/= c2*)
(*Dans cette implémentation : est_case_voisin c1 c2 => (est_libre_seg c1 c2 conf) = true*)
let rec est_libre_seg_bis (c1:case)(vec,dx:vecteur*int)(conf:configuration):bool =
  match c1,(vec,dx) with
  | (i1,j1,k1),((i,j,k),1)->true
  | (i1,j1,k1),((i,j,k),dx)->let ci=(i1+i,j1+j,k1+k) in (quelle_couleur ci conf)=Libre && est_libre_seg_bis ci ((i,j,k),dx-1) conf ;;

(*si c1=c2, on aurait une boucle infinie*)
let est_libre_seg (c1:case)(c2:case)(conf:configuration):bool =
  est_libre_seg_bis c1 (vec_et_dist c2 c1) conf ;;

est_libre_seg (0,0,0) (2,0,2) ([((0,0,0),Rouge);((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);; 

(*- : bool = true*)

est_libre_seg (0,0,0) (1,0,1) ([((0,0,0),Rouge);((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true*)

est_libre_seg (0,0,0) (2,0,2) ([((0,0,0),Rouge);((1,0,1),Rouge);((2,0,2),Rouge);((-1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = false*)

(*Q23*)

(*
Spécification : est_saut :
Profil : case->case->conf->bool
Sémantique : est_saut c1 c2 conf revoie true si:
  1) c1 n'est pas Libre dans la configuration conf
  2) c2 est Libre dans conf
  3) il existe un pivot p entre c1 et c2 dans conf
  4) les segments entre c1 et p, et entre p et c2 sont libres dans conf
  sinon est_saut c1 c2 conf renvoie false
Exemples :
  1) est_saut (0,0,0) (0,2,2) ([((0,0,0),Rouge);((0,1,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = true
  2) est_saut (-1,-1,0) (3,3,0) ([((0,0,0),Rouge);((1,1,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = false
  3) est_saut (-1,-1,0) (3,3,0) ([((1,1,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = true

Réalisation :
Algorithme :
Tout d'abord on vérifié qu'un pivot p pourrait exister entre c1 et c2 en utilisant la fonction calcul_pivot
(c-à-d si c1 et c2 sont alignées et si un mileu existe). Si p ne peut pas exister on renvoie false.
Ensuite on vérifie que le pivot hypothètique p est bien rempli, sinon on renvoie false.
Ensuite on vérifie que les segments entre c1 et p, et entre p et c2 sont libres dans conf, sinon on renvoie false.
Et finalement on vérifie que c2 est Libre dans conf.
Si toutes ses conditions remplies on renvoie true.
*)

(*Conditions d'un saut valide : [prises du sujet]
  1) la case c1 contienne un pion de la couleur du joueur
  2) la case c2 soit une case libre valide du plateau (dans l’étoile)
  3) il existe une case exactement à mi-distance entre c1 et c2 qui contient un pion de n’importe
     quelle couleur. Cette case est appelée le pivot p
  4) toutes les cases (il peut ne pas y en avoir) entre c1 et p et entre p et c2 sont vides.
*) 

let est_saut (c1:case)(c2:case)(conf:configuration):bool =
  let piv = calcul_pivot c1 c2 in
  match piv with
  | None -> false
  | Some piv -> (quelle_couleur piv conf)<>Libre && est_libre_seg c1 piv conf && est_libre_seg piv c2 conf && (quelle_couleur c2 conf)=Libre;;

est_saut (0,0,0) (0,2,2) ([((0,0,0),Rouge);((0,1,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true -> le pivot (0,1,1) existe, et la case (0,2,2) est Libre,
et les segements entre les cases et le pivot est libre*)

est_saut (-1,-1,0) (3,3,0) ([((0,0,0),Rouge);((1,1,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = false -> le segment entre c1 et le pviot n'est pas Libre : il existe la case (0,0,0)*)

est_saut (-1,-1,0) (3,3,0) ([((1,1,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true -> le pivot (1,1,0) existe, et la case (3,3,0) est Libre,
et les segements entre les cases et le pivot est libre*)

(*[Spécification + Réalisation]*)

(*Equations récursives:
   1) est_saut_miltiple c1::c2::[] conf = est_saut c1 c2
   1) est_saut_miltiple c1::c2::r conf = est_saut && est_saut_miltiple c2::r conf
   3) est_saut_miltiple _ conf = false ... cette ligne n'est pas nécessaire car l'énoncé spécifie qu'il y a forcément au moins 2 cases dans la case liste
*) 

(*Q24*)

(*
Spécification : est_saut :
Profil : case list->conf->bool
Sémantique : est_saut_multiple [c0;c1;...;cn-1;cn] conf revoie true si (est_saut ci ci+1 conf) est
vraie pour chaque 0 <= i < (List.length case)-1
Exemples :
1) est_saut_multiple [(0,0,0);(2,0,2)] ([((0,0,0),Rouge);((1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = true
2) est_saut_multiple [(0,0,0);(2,0,2);(0,2,2)] ([((1,0,1),Vert);((1,1,2),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = true
3) est_saut_multiple [(0,0,0);(2,0,2);(0,2,2)] ([((0,0,0),Rouge);((1,0,1),Vert);((1,1,2),Rouge);((0,2,2),Jaune)],[Vert;Rouge;Jaune],3) = false

Réalisation :
Algorithme :
On parcourt la case list donnée en entrée jusqu'à la fin, en testant si est_saut est vraie pour
chaque ci,ci+1 de la liste. Si est_saut est vraie pour chaque couple de 2 cases succéssives dans
la case list, est_saut_miltiple renvoie true, sinon elle renvoie false.
*)

let rec est_saut_multiple (cl:case list)(conf:configuration):bool =
  match cl with
  | c1::c2::[] -> est_saut c1 c2 conf
  | c1::c2::r -> est_saut c1 c2 conf && est_saut_multiple (c2::r) conf;; (*| _ -> false*) 

est_saut_multiple [(0,0,0);(2,0,2)] ([((0,0,0),Rouge);((1,0,1),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true -> le pivot (1,0,1) existe, et la case (2,0,2) est Libre,
et les segements entre les case et les pivots sont tous libres*)

est_saut_multiple [(0,0,0);(2,0,2);(4,0,4)] ([((0,0,0),Rouge);((1,0,1),Vert);((3,0,3),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);; 
(*- : bool = true -> les pivots (1,0,1),(3,0,3) existent, et les cases (2,0,2),(4,0,4) sont Libres,
et les segements entre les cases et les pivots sont tous libres*)

est_saut_multiple [(0,0,0);(2,0,2);(0,2,2)] ([((1,0,1),Vert);((1,1,2),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true -> les pivots (1,0,1),(1,1,2) existent, et les cases (2,0,2),(0,2,2) sont Libres
 [c'est spécifié qu'il ne faut pas vérifier que (case de départ in conf)]
 et les segements entre les case et les pivots sont tous libres*)

est_saut_multiple [(0,0,0);(2,0,2);(0,2,2)] ([((0,0,0),Rouge);((1,0,1),Vert);((1,1,2),Vert);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true -> les pivots (1,0,1),(1,1,2) existent, et les cases (2,0,2),(0,2,2) sont Libres,
et les segements entre les cases et les pivots sont tous libres*)

est_saut_multiple [(0,0,0);(2,0,2);(0,2,2)] ([((0,0,0),Rouge);((1,0,1),Vert);((1,1,2),Rouge);((0,2,2),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = false -> une des cases d'arrivée intermédiaire, (0,2,2), n'est pas Libre*)

est_saut_multiple [(0,0,0);(4,0,4)] ([((0,0,0),Rouge);((2,0,2),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;
(*- : bool = true -> la case de départ (0,0,0) est remplie, le pivot (2,0,2) existe, et la case (4,0,4) est Libre
et les segements entre les cases et les pivots sont tous libres*)

(* Q25 *) 

(* Incorporation des sauts multiples dans tous les 3 fonctions de la section précédente *) 

let rec last_of (f:'a list) : 'a = (* Fontion qui renvois le dernier élément d'une liste *) 
  match f with 
  | [a] -> a
  | a::b -> last_of b ;; 


(* Implémentaiton de la fonction de test des coups valides *) 

let rec est_coup_valide_2 (conf:configuration) (c:coup):bool=
  match conf,c with 
  |([],_,_),(Du(c1,c2))->false
  |(((a,b)::r),(t::y),x),(Du(c1,c2))->(sont_case_voisines c1 c2)&&((quelle_couleur c1 conf)=t)&&(est_dans_losange c2 x)&&((quelle_couleur c2 conf)=Libre) (*|| (est_coup_valide_2 (r,(t::y),x) (Du(c1,c2)))*)
  |(((_, _)::_, _::_, _), Sm []) ->false (* Cas des coups multiples pour une configuration vide et sans saut *) 
  |(((a,b)::r),(t::y),x),(Sm(e::f)) -> (est_saut_multiple (e::f) (((a,b)::r),(t::y),x)) && (est_dans_losange (List.hd (List.rev f)) x);; 
  
est_coup_valide_2 ([((-3,2,1),Rouge);((-2,2,0),Vert);((0,2,-2),Vert)],[Vert;Rouge;Jaune],3) (Sm([(-3,2,1);(-1,2,-1);(1,2,-3)])) (* - : bool = true *) (* Le test a été vérifié sur le simulateur *)  ;; 
  
(* Implémentation de la fonction d'aplication des coups *) 

let rec appliquer_coup_2 (conf: configuration) (c: coup): configuration =
  match conf, c with 
  |(((a,b)::r),(t::y),x),(Du(c1,c2))-> if a=c1 then (((c2,b)::r),(t::y),x) else (appliquer_coup_2 (r@[(a,b)],(t::y),x) (Du(c1,c2)))
  | (((a,b)::r),(t::y),x),(Sm(e::f)) -> if a=e then ((((last_of f),b)::r),(t::y),x) else (appliquer_coup_2 (r@[(a,b)],(t::y),x) (Sm(e::f))) ;; 
                                                                   
appliquer_coup_2 ([((-3,2,1),Rouge);((-2,2,0),Vert);((0,2,-2),Vert)],[Vert;Rouge;Jaune],3) (Sm([(-3,2,1);(-1,2,-1);(1,2,-3)])) ;; (* - : configuration =
([((1, 2, -3), Rouge); ((-2, 2, 0), Vert); ((0, 2, -2), Vert)],
 [Vert; Rouge; Jaune], 3) *) 
                                                                                                                                  
(* En reprennant le test de coup_est_valide_2 le coup est bien appliquer *) 
  
  
(* Implémentation de la fonction de mise à jour de la configuration *)


(*On vérifie que le saut multiples est possible et donc si le déplacement peut être effectué *)
let message_coup_valide_2 (message:string) (conf:configuration) ((Sm(e::f)):coup):string=
  if ((est_coup_valide conf (Sm(e::f)) = false )) then 
    let message=message^"Ce deplacement n'est pas autorise car le coup n'est pas valide." in
    message
  else
    message;;

(*On vérifie si c'est bien au joueur possèdant le pion c1 de jouer*)
let message_couleur_2 (message:string) ((((a,b)::r),(t::y),x):configuration) ((Sm(e::f)):coup):string=
  if ((quelle_couleur e (((a,b)::r),(t::y),x))<>t) then 
    let message=message^"Ce n'est pas au tour de ce joueur de jouer." in
    message
  else
    message;;

(*On vérifie si la case où l'on veut déplacer le pion est libre ou si elle est occupé par un autre joueur*) 
let message_couleur_2 (message:string) (conf:configuration) ((Sm(e::f)):coup):string=
  if ((quelle_couleur (last_of f) conf)<>Libre) then 

    let message=message^"Cette case n'est pas Libre , un autre joueur occupe cette case." in
    message
  else
    message;;

(*On vérifie si la case où l'on veut effectuer le déplacement est dans le losange ,donc le terrain de jeu*)
let message_losange_2 (message:string) ((((a,b)::r),(t::y),x):configuration) ((Sm(e::f)):coup):string=
  if (est_dans_losange (last_of f ) x)=false then 
    let message=message^"Cette case n'est pas dans le losange ou il est autorise de jouer." in
    message
  else
    message;;

let raison_erreur_2 (c:configuration) (coup:coup):string=
  let message:string="" in
  let message=(message_coup_valide_2 message c coup) in
  let message=(message_couleur_2 message c coup) in
  let message=(message_couleur_2 message c coup) in
  let message=(message_losange_2 message c coup) in
  message;;

let mettre_a_jour_configuration_2 (c:configuration) (coup:coup):configuration= 
  if (est_coup_valide_2 c coup)=false then failwith(raison_erreur_2 c coup)
  else
    appliquer_coup_2 c coup  ;;

mettre_a_jour_configuration_2 ([((-3,2,1),Rouge);((-2,2,0),Vert);((0,2,-2),Vert)],[Vert;Rouge;Jaune],3) (Sm([(-3,2,1);(-1,2,-1);(1,2,-3)])) ;; (* Les deux fonctions précédentes sont bien vérifiées *) ;; 

(* VERIFIER UNE PARTIE *)

(* Q26 *) 

let fst3 (a, _, _) = a ;; 
let snd3 (_, b, _) = b ;; 
let thrd3 (_, _, c) = c ;; 
  
(* Implémentation de la fonction score *) 

let test_joueur (coul : couleur ) (couple : case_coloree ): int = 
  let ca,co = couple in if ( co = coul) then (fst3 ca) else 0;; 

let score (conf: configuration)  (j: couleur)  : int = 
  let liste, _, _ = conf in
  List.fold_left (fun acc couple -> (test_joueur j couple) + acc) 0 liste ;; 

score ([((-3,2,1),Rouge);((-2,2,0),Vert);((0,2,-2),Vert)],[Vert;Rouge;Jaune],3) Rouge (* - : int = -3 *) ;; 
score ([((-3,2,1),Rouge);((-2,2,0),Vert);((0,2,-2),Vert);((2,-1,2),Rouge)],[Vert;Rouge;Jaune],3) Rouge ;; (* - : int = -1 *)
score ([((-3,2,1),Rouge);((-2,2,0),Vert);((0,2,-2),Vert);((2,-1,2),Rouge)],[Vert;Rouge;Jaune],3) Vert ;; (* - : int = -2 *)
                                                                                         
(* Implémentation de la fonction score_gagnant *) 

let rec generate_l (n:int) : int list = (* generate_l n renvois une liste d'entier allant de 1 à n dans l'ordre décrissant *)
  match n with 
  |1 -> [1] 
  |x -> (generate_l (x-1))@[x] ;; 



let score_gagnant (m:dimension) : int = (* score_gagnant m renvois le score qu'un joueur doit avoir pour remporter une partie sur un plateau de dimension m *)
  List.fold_left (fun ac i -> i*((m*2)-(i-1)) + ac) 0 (generate_l m) ;; 

score_gagnant 3 (* - : int = 28 *) (* Pour une dimension de 3, le score gagnat est de 28, en effet on constate que pour une dimension m le score gagnat est de
                                         1(2m) + 2(2m-2) + ... + m(2m-m) *) ;; 

(* Q27 *) 

let gagne (conf:configuration) : bool= (* gagne conf renvois true si la configuration est gagnante pour le joueur dont c le tour de jouer et false sinon *) 
  match conf with 
  |(_, [], _) -> false 
  |a,x::y,c -> if (score conf x) = ( score_gagnant c) then true else false ;; 

gagne ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert);((4,-3,-1),Rouge);((4,-2,-2),Rouge);((4,-1,-3),Rouge);((1,2,-3),Jaune)],[Vert;Rouge;Jaune],3)  (* - : bool = false *)  (* Le joueur vert n'a effectivement pas 
                                                                                                                                                                                                         une configuration gagnanate ici *) ;; 
gagne ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert);((4,-3,-1),Rouge);((4,-2,-2),Rouge);((4,-1,-3),Rouge);((1,2,-3),Jaune)],[Rouge;Vert;Jaune],3) (* - : bool = true *) ;; 

(* 28 *) 

(* Implémentation non reccursive de la fonction est_partie *) 

let changer_config (conf:configuration) (c:coup) : configuration = (* La fonction qui prend une configuration et un coup et applique un coup en s'assurant de tourner la configuration *) 
  tourner_config ( mettre_a_jour_configuration_2 conf c ) ;; 
  

let est_partie (conf:configuration) (list_coup:coup list) : couleur  = (* est_partie conf list_coup  renvois la couleur du joueur gagnant après application des coups de la liste si aucun joeur n'est gagnant il renvois Libre pour indiquer qu'aucune couleur n'est gagnante  *)
  let c1,l1,n1 = List.fold_left changer_config conf list_coup in
  if List.length l1 = 1 then 
    let a::[] = l1 in if ( score conf a ) = ( score_gagnant n1) then a else Libre 
  else if List.length l1 = 2 then  
    let a::b::[] = l1 in if ( score conf a = score_gagnant n1 ) then a else if ( score conf b = score_gagnant n1 ) then b else Libre
  else if List.length l1 = 3 then 
    let a::b::c::[] = l1 in if ( score conf a = score_gagnant n1 ) then a else if ( score conf b = score_gagnant n1 ) then b else if ( score conf c = score_gagnant n1) then c else Libre 
  else if List.length l1 = 6 then let a::b::c::d::e::f::[] = l1 in 
    if ( score conf a = score_gagnant n1 ) then a 
    else if ( score conf b = score_gagnant n1) then b 
    else if ( score conf c = score_gagnant n1) then c
    else if ( score conf d = score_gagnant n1) then d
    else if ( score conf e = score_gagnant n1) then e
    else if ( score conf f = score_gagnant n1) then f
    else Libre 
  else Libre ;; 

(* Compte tenu du fait que la fonction utilise la fonction mettre_a_jour configuration_2 de la question 25 si un des coups de la liste n'est pas valide la fonction retournera un message d'erreur spécifiant le problème *)

(* CONFIGURATION ET COUPS POSSIBLES *) 

(* 29 *) 

(*ANCIENNE IMPLÉMENTATION*)

(*
  let verifie_voisin_libre (conf:configuration) (c:case) (l:'a list) (n:int) : (case*coup) list = (* Fonction qui vérifie vérifie si une case voisine est un coup possible *) 
    let x,y,z = c in 
    match n with 
    |1 -> if est_coup_valide_2 conf (Du((x,y,z),(x,y+1,z-1))) then ((x,y+1,z-1),Du((x,y,z),(x,y+1,z-1)))::l else [(c,Du(c,c))] 
    |2 -> if est_coup_valide_2 conf (Du((x,y,z),(x,y-1,z+1))) then ((x,y-1,z+1),Du((x,y,z),(x,y-1,z+1)))::l else [(c,Du(c,c))] 
    |3 -> if est_coup_valide_2 conf (Du((x,y,z),(x+1,y,z-1))) then ((x+1,y,z-1),Du((x,y,z),(x+1,y,z-1)))::l else [(c,Du(c,c))] 
    |4 -> if est_coup_valide_2 conf (Du((x,y,z),(x-1,y,z+1))) then ((x-1,y,z+1),Du((x,y,z),(x-1,y,z+1)))::l else [(c,Du(c,c))] 
    |5 -> if est_coup_valide_2 conf (Du((x,y,z),(x+1,y-1,z))) then ((x+1,y-1,z),Du((x,y,z),(x+1,y-1,z)))::l else [(c,Du(c,c))]  
    |6 -> if est_coup_valide_2 conf (Du((x,y,z),(x-1,y+1,z))) then ((x-1,y+1,z),Du((x,y,z),(x-1,y+1,z)))::l else [(c,Du(c,c))]  ;; 


  let est_coup_voisin (conf:configuration) (c:case) : (case*coup) list = (* Fonction qui renvois la liste des cases voisines sur lesquels un déplacement unitaire est possible aisni que le coup pour y accéder *)  
    List.fold_left (verifie_voisin_libre conf c) ([]) [1;2;3;4;5;6] ;; 
  

let calcul_translation (c:case)  (l:'a list ) (n:int) : 'b list = (* Fonction qui prend en compte toutes les cases qui sont sur la même ligne que c et renvois ces translations *)  
  match n with 
  |1 -> (translate c (0,-1,1))::l
  |2 -> (translate c (0,-2,2))::l 
  |3 -> (translate c (0,-3,3))::l
  |4 -> (translate c (0,-4,4))::l
  |5 -> (translate c (0,1,-1))::l
  |6 -> (translate c (0,2,-2))::l
  |7 -> (translate c (0,3,-3))::l
  |8 -> (translate c (0,4,-4))::l
  |9 -> (translate c (1,0,-1))::l
  |10 -> (translate c (2,0,-2))::l
  |11 -> (translate c (3,0,-3))::l
  |12 -> (translate c (4,0,-4))::l
  |13 -> (translate c (-1,0,1))::l
  |14 -> (translate c (-2,0,2))::l
  |15 -> (translate c (-3,0,3))::l
  |16 -> (translate c (-4,0,4))::l
  |17 -> (translate c (1,-1,0))::l
  |18 -> (translate c (2,-2,0))::l
  |19 -> (translate c (3,-3,0))::l
  |20 -> (translate c (4,-4,0))::l
  |21 -> (translate c (-1,1,0))::l
  |22 -> (translate c (-2,2,0))::l
  |23 -> (translate c (-3,3,0))::l
  |24 -> (translate c (-4,4,0))::l ;; (* La fonction les 4 directions possibles depuis la case c et les donc les 8 sens *) ;;

(* Pour chaque directions on considère le nombre maximum de cases sur la même ligne pour une configuration de dimension 3, on les énnumère tous *) 

let liste_transla (c:case) : 'b list  = (* La fonction renvois tous les sauts simples depuis la case c *) 
  List.fold_left ( calcul_translation c) [] [1;2;3;4;5;6;7;8;9;10;11;12;13;14;15;16;17;18;19;20;21;22;23;24] ;; 
  
let rec list_sauts_simples (conf:configuration) (c:case) (l:'a list): (case*coup)  list = 
  match c,l with 
  |c,[] -> []
  |c,a::b -> if (est_coup_valide_2 conf (Sm(c::a::[]))) then [(a,Sm(c::a::[]))]@(list_sauts_simples conf c b) else list_sauts_simples conf c b ;; 
  
(*Q29*)
(* Implémentation de la fonction coup_possibles *)  ;;
 
let coup_possibles (conf:configuration) (c:case) : (case*coup) list = 
( est_coup_voisin conf c )@(list_sauts_simples conf c (liste_transla c)) ;; *)



(*
Réalisation : genere_etoile_vide :

Profil : dim -> case list

Sémantique : genere_etoile_vide dim = la liste de toutes les cases présentes dans
un plateau de dimension dim

Exemples :
1) genere_etoile_vide 1 = [(-1, -1, 2); (-1, 0, 1); (-1, 1, 0); (-1, 2, -1); (0, -1, 1); (0, 0, 0); (0, 1, -1); (1, -1, 0); (1, 0, -1); (2, -1, -1); (1, -2, 1); (1, 1, 2); (-2, 1, 1)]
2) genere_etoile_vide 2 = [(-2, -2, 4); (-2, -1, 3); (-2, 0, 2); (-2, 1, 1); [...] ; (2, -4, 2); (2, -3, 1); (1, -3, 2); (1, 2, 3); (-3, 1, 2); (-3, 2, 1); (-4, 2, 2)]
3) genere_etoile_vide 3 = [(-3, -3, 6); (-3, -2, 5); (-3, -1, 4); (-3, 0, 3); (-3, 1, 2); (-3, 2, 1); [...] (4, -2, -2); (4, -1, -3); (5, -3, -2); (5, -2, -3); (6, -3, -3); (3, -6, 3); (3, -5, 2); (3, -4, 1); (2, -5, 3); (2, -4, ...); ...]

Spécification :

Algorithme :
On génère tout d'abord toutes les cases du grand triangle haut, et puis on génère les trois petites étoiles
correspondant aux trois camps non-inclus dans le grand triangle haut. Finalement on concatène les listes de
toutes ces cases

Implémentation :
*)
let genere_etoile_vide (dim:int): case list =
  let triangle_haut = remplir_triangle_haut (1+3*dim) (-dim,-dim,2*dim) in
  let triangle_bas_gauche = remplir_triangle_bas (dim) (dim,-(2*dim),dim) in
  let triangle_bas_droite = remplir_triangle_bas (dim) (dim,1,dim+1) in
  let triangle_bas_bas = remplir_triangle_bas (dim) (-dim-1,1,dim) in
  triangle_haut@triangle_bas_gauche@triangle_bas_droite@triangle_bas_bas;;


genere_etoile_vide 1;;
genere_etoile_vide 2;;
genere_etoile_vide 3;;

(*
Réalisation : recupere_du :

Profil : case list -> case -> (case*coup) list

Sémantique : recupere_du conf etoile c = tous les déplacements unitaires possibles etoile
à partir de la case c dans le plateau courante.
(Les DUs qui ne sont pas des coups valides sont enlevés plus tard dans une autre fonction)

Exemples :
1) recupere_du (genere_etoile_vide 1) (0,0,0) =
[((1, 0, -1), Du ((0, 0, 0), (1, 0, -1)));
((1, -1, 0), Du ((0, 0, 0), (1, -1, 0)));
((0, 1, -1), Du ((0, 0, 0), (0, 1, -1)));
((0, -1, 1), Du ((0, 0, 0), (0, -1, 1)));
((-1, 1, 0), Du ((0, 0, 0), (-1, 1, 0)));
((-1, 0, 1), Du ((0, 0, 0), (-1, 0, 1)))]

2) recupere_du (genere_etoile_vide 3) (-6,3,3) =
[((-5, 3, 2), Du ((-6, 3, 3), (-5, 3, 2)));
((-5, 2, 3), Du ((-6, 3, 3), (-5, 2, 3)))]

3) recupere_du (genere_etoile_vide 1) (-6,3,3) = []

Spécification :

Algorithme :
On parcourt la liste de toutes les cases dans un plateau de dimension n avec un List.fold_left.
Pour chaque case_i de la liste - on vérifie si le paramètre c et case_i sont des cases voisines,
et si oui on ajoute la case_i ainsi que la déplacement unitaire de c à case_i en forme couple à notre
(case*coup) list

Implémentation :
*)
let recupere_du (etoile:case list) (c:case) : (case*coup) list =
  List.fold_left (fun acc case_i ->
      if (sont_case_voisines c case_i) then
        (case_i,Du(c,case_i))::acc
      else
        acc
    ) [] etoile;; 

recupere_du (genere_etoile_vide 1) (0,0,0);;
recupere_du (genere_etoile_vide 3) (-6,3,3);;
recupere_du (genere_etoile_vide 1) (-6,3,3);;

(*
Réalisation : recupere_ss :

Profil : conf -> case list -> case -> (case*coup) list

Sémantique : recupere_ss conf etoile c = tous les sauts simples - ça veut dire les
sauts au-desus un seul pion - possibles à partir de la case c dans le plateau courante.
(Les SSs qui ne sont pas des coups valides sont enlevés plus tard dans une autre fonction)

Exemples :
1) recupere_ss ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) (4,-3,-1)
=
[((6, -3, -3), Sm [(4, -3, -1); (6, -3, -3)]); ((2, -1, -1), Sm [(4, -3, -1); (2, -1, -1)]); ((2, -3, 1), Sm [(4, -3, -1); (2, -3, 1)])]

2) recupere_ss ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) (5,-3,-2)
=
[((3, -1, -2), Sm [(5, -3, -2); (3, -1, -2)])]

Spécification :

Algorithme :
On parcourt la liste de toutes les cases dans un plateau de dimension n avec un List.fold_left.
Pour chaque case_i de la liste - on vérifie si on peut sauter de c à case_i,
et si oui on ajoute la case_i ainsi que ce saut de c à case_i en forme couple à notre
(case*coup) list

Implémentation :
*)
let recupere_ss (conf:configuration) (etoile:case list) (c:case) : (case*coup) list =

  let cases_couleurs,joueurs,dim = conf in
  List.fold_left (fun acc case_i ->
      if est_saut c case_i conf && (List.mem (case_i) etoile) then
        (case_i,Sm([c;case_i]))::acc
      else
        acc
    ) [] etoile;; 

recupere_ss ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) (4,-3,-1);;

recupere_ss ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) (5,-3,-2);;


(*
Réalisation : enleve_cases_deja_atteintes :

Profil : case list -> (case*coup) list -> (case*coup) list

Sémantique : enleve_cases_deja_atteintes etoile sauts_possibles = le plateau temporaire qui contiennent chaque
case d'une configuration de dimension n, excluant les cases qui ont déjà été atteintes par des sauts précédents

Spécification :

Algorithme :
On parcourt le plateau temporaire nommé etoile avec List.fold_left, et si une case donnée a déjà été atteinte,
on le jète, sinon on le garde.

Implémentation :
*)
let enleve_cases_deja_atteintes (etoile:case list) (sauts_possibles:(case*coup) list) : case list =
  let cases_atteintes = List.map (fun (case,coup) -> case) sauts_possibles in
  List.fold_left (fun acc case ->
      if List.mem case cases_atteintes then
        acc
      else
        case::acc
    ) [] etoile;;

(*
Réalisation : recupere_sm :

Profil : conf -> case list -> case*coup -> (case*coup) list

Sémantique : recupere_sm conf etoile (c,Sm([case_liste])) = tous les sauts multiples
possibles à partir du coup donné en paramètre - c'est à dire tous les SMs qui sont
réalisables à partir de un/plusieurs extensions des cases au domaine case_liste
(Les SMs qui ne sont pas des coups valides sont enlevés plus tard dans une autre fonction)

Exemples:

1) recupere_sm ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((4, -1, -3),Sm([(4, -1, -3)])) ;;
=
[((-2, 5, -3), Sm [(4, -1, -3); (-2, 5, -3)]);
((6, -3, -3), Sm [(4, -1, -3); (6, -3, -3)])]

2) recupere_sm ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((3, 0, -3), Sm ([(5, -2, -3);(3, 0, -3)]))
=
[((-1, 4, -3), Sm [(5, -2, -3); (3, 0, -3); (-1, 4, -3)])]

3) recupere_sm ([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((-6, 3, 3), Sm([(-6, 3, 3)])) ;;
=
[((-4, 3, 1), Sm [(-6, 3, 3); (-4, 3, 1)]);
((-2, 3, -1), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1)]);
((0, 3, -3), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3)]);
((2, 1, -3), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3)]);
((4, -1, -3), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3); (4, -1, -3)]);
((6, -3, -3), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3); (4, -1, -3); (6, -3, -3)])]

Spécification :

Algorithme :
On récupère tous les sauts simples possibles à partir de la case d'arrivée en paramètre.
On enlève tous ces sauts de l'étoile temporaire de la fonction, pour éviter de trouver
plusieurs solutions de sauts à une même case.
On parcourt la (case*coup) liste des prochains sauts possibles avec un List.fold_left.
Pour chaque (case_i,coup_i) de cette liste, on concatène la case_i à la liste de cases
du coup de constructeur Sm donné en paramètre, et on obtient un nouveau_coup. Vu que la
fonction recupere_ss vérifie déjà que ses résultats sont bien des sauts valides, on n'est pas
obligé de le revérifier à chaque étape - à condition que le coup donné dans l'appel initiale de
la fonction est bien un saut valide. On ajoute la couple (case_i,{nouveau_coup}) à la tête de
notre liste de (case*coup) accumulée, et on appelle aussi recupere_sm récursivement sur ce nouveau
coup, et on concatène la liste des résultats de cet appel à notre liste de (case*coup) aussi

Implementation :
*)
let rec recupere_sm (conf:configuration) (etoile:case list) (c,saut:case*coup) : (case*coup) list =
  let prochains_sauts_simples_possibles = recupere_ss conf etoile c in
  let etoile = enleve_cases_deja_atteintes etoile (prochains_sauts_simples_possibles@[(c,saut)]) in
  if etoile <> [] then
    List.fold_left (fun acc (c_arr,coup_i) ->
        let Sm (case_liste) = saut in
        let nouveau_chaine = case_liste@[c_arr] in
        let nouvelle_etoile = enleve_cases_deja_atteintes etoile ((c_arr,Sm(nouveau_chaine))::acc) in
          
        (c_arr, Sm(nouveau_chaine))::((recupere_sm conf nouvelle_etoile (c_arr,Sm(nouveau_chaine)))@acc)
      ) [] prochains_sauts_simples_possibles
  else
    [];;

recupere_sm ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((4, -1, -3),Sm([(4, -1, -3)]));;
recupere_sm ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((3, 0, -3), Sm ([(5, -2, -3);(3, 0, -3)]));;
recupere_sm ([((5,-3,-2),Vert);((3, -3, 0),Vert);((3, -2, -1),Vert);((5,-2,-3),Vert);((4,-3,-1),Vert);((4,-2,-2),Vert);((4,-1,-3),Vert);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((5, -2, -3), Sm([(5, -2, -3);(3, 0, -3)]));;

recupere_sm ([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3) (genere_etoile_vide 3) ((-6, 3, 3), Sm([(-6, 3, 3)]));; 

(*
Réalisation : enleve_coups_invalides :

Profil : conf -> (case*coup) list -> (case*coup) list

Sémantique : enleve_coups_invalides conf sauts_possibles = la liste de tous les coups valides à partir de la liste
de tous les sauts possibles dans la configuration conf

Spécification :

Algorithme :
On parcourt la liste de tous les sauts possibles avec List.fold_left, et si c'est aussi un coup valide on le garde
dans la liste de sortie, sinon on le jète

Implémentation :
*)
let enleve_coups_invalides (conf:configuration) (sauts_possibles:(case*coup) list) : (case*coup) list =
  List.fold_left(
    fun acc saut ->
      if (est_coup_valide_2 conf (snd saut)) then 
        saut::acc
      else
        acc
  ) [] sauts_possibles;; 


(*
Réalisation : coup_possibles :

Profil : conf -> case -> (case*coup) list

Sémantique : coup_possibles conf c = la liste de tous les coups qui sont possibles
à partir de la case c dans la configuration conf

Exemples :
1) coup_possibles([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3) (-6,3,3)
=
[((6, -3, -3), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3); (4, -1, -3); (6, -3, -3)]);
((4, -1, -3), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3); (4, -1, -3)]);
((2, 1, -3),  Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3)]);
((0, 3, -3),  Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3)]);
((-2, 3, -1), Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1)]);
((-4, 3, 1),  Sm [(-6, 3, 3); (-4, 3, 1)]);
((-5, 2, 3),  Du ((-6, 3, 3), (-5, 2, 3)))]

2) coup_possibles([((0, 0, 0),Vert);(0,-1,1),Rouge],[Vert;Rouge;Jaune],2) (0,0,0) =
[((0, -2, 2), Sm [(0, 0, 0); (0, -2, 2)]);
((-1, 0, 1), Du ((0, 0, 0), (-1, 0, 1)));
((-1, 1, 0), Du ((0, 0, 0), (-1, 1, 0)));
((0, 1, -1), Du ((0, 0, 0), (0, 1, -1)));
((1, -1, 0), Du ((0, 0, 0), (1, -1, 0)));
((1, 0, -1), Du ((0, 0, 0), (1, 0, -1)))]

3) coup_possibles([((0, 0, 0),Vert);(0,-1,1),Rouge],[Vert;Rouge;Jaune],1) (0,0,0) =
[((-1, 0, 1), Du ((0, 0, 0), (-1, 0, 1)));
((-1, 1, 0), Du ((0, 0, 0), (-1, 1, 0)));
((0, 1, -1), Du ((0, 0, 0), (0, 1, -1)));
((1, -1, 0), Du ((0, 0, 0), (1, -1, 0)));
((1, 0, -1), Du ((0, 0, 0), (1, 0, -1)))]

Spécification :

Algorithme :
On génère un plateau vide de la configuration pour donner aux fonctions annexes.
On récupère tous les déplacements possibles dans un plateau de dimension dim.
On récupère tous les sauts multiples possibles à partir de la couple
(c,Sm([c])) où 'c' est la case donnée en paramètre, et Sm([c]) et un coup de constructeur 
Sm qui n'effectue aucun vrai saut - le paramètre est comme ça car recupere_sm va immédiatement
étendre cette liste en trouvant les premiers sauts possibles. On concatène les listes des
déplacements unitaires, et les listes des sauts, et puis finalement on enlève tous les coups
invalides de cette liste produite.

Implémentation :
*) 
let coup_possibles (conf:configuration) (c:case) : (case*coup) list =
  let cases_colorees,joueurs,dim = conf in
  let etoile = (genere_etoile_vide dim) in
  let du_possible = recupere_du etoile c in
  let sm_possibles = recupere_sm conf etoile (c,Sm([(c)])) in
  let tous_sauts_possibles = du_possible@sm_possibles in
  enleve_coups_invalides conf tous_sauts_possibles;;
  
coup_possibles([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3) (-6,3,3);;
coup_possibles([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3) (3,0,-3);;

coup_possibles([((0, 0, 0),Vert);(0,-1,1),Rouge],[Vert;Rouge;Jaune],2) (0,0,0);;

coup_possibles([((0, 0, 0),Vert);(0,-1,1),Rouge],[Vert;Rouge;Jaune],1) (0,0,0);;

(* Lorsque l'on observe une liste (case*coup) vide c'est qu'il n'y a pas de coups *) ;; 
  


(* 30 *) 

(*
Spécification : recupere_pions_joueur :

Profil : configuration -> coup

Sémantique : recupere_pions_joueur conf = une liste de chaque pion de la couleur du joueur dont c'est son tour dans la configuration conf
Exemples :

1) recupere_pions_joueur ([((0, 0, 0),Vert);(0,-1,1),Rouge],[Vert;Rouge;Jaune],2) = [(0, 0, 0)]
2) recupere_pions_joueur ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert)];[Vert;Rouge;Jaune],1) = [(4,2,2)] 
3) recupere_pions_joueur ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert)];[Jaune;Vert;Rouge],1) = []

Réalisation :

Algorithme :

On parcourt la liste de (case*couleur) de la configuration avec List.fold_right, et
si une case donnée est remplie par un pion de la couleur du joueuer, on ajoute cette
case à notre liste ce cases données en sortie
*)
let recupere_pions_joueur (conf:configuration) : case list =
  let cases_couleurs,j::t,dim = conf in
  List.fold_right (fun elem acc -> if ((snd elem))=j then (fst elem)::acc else acc) cases_couleurs [];;


(*
Spécification : coup_max_score_de_coups_possibles :

Profil : configuration -> case -> int*coup

Sémantique : coup_max_score_de_coups_possibles conf c = le couple (score*coup) qui est le coup dans conf qui augmente le score du joueur le plus à partir de la case c
Exemples :

1) coup_max_score_de_coups_possibles (remplir_init [Vert;Rouge;Jaune] 3) (-4,1,3) = (-3, Du ((-4, 1, 3), (-3, 0, 3)))
2) coup_max_score_de_coups_possibles (remplir_init [Vert;Rouge;Jaune] 3) (-5, 2, 3) = (-3, Sm [(-5, 2, 3); (-3, 2, 1)])
3) coup_max_score_de_coups_possibles (remplir_init [Vert;Rouge;Jaune] 3) (-4, 3, 1) = (-3, Du ((-4, 3, 1), (-3, 2, 1)))

Réalisation :

Algorithme :

On parcourt la liste de (case*coup) fournie par la fonction coup_possibles avec List.fold_left, et
si le score d'un coup donnée est supérieur au score du coup de score maximum courant, on remplace
le couple (ancien_score*ancien_coup) avec ce nouveau couple (nouveau_score*nouveau_coup). On renvoie
à la fin le score le plus haut possible et le coup pour obtenir ce score.
*)
let coup_max_score_de_coups_possibles (conf:configuration) (c:case) : int*coup = 
  let cases_couleurs,joueurs,dim = conf in
  let coup_possibles = coup_possibles conf c in
  (*let coup_possibles_sans_cases = List.map(fun (case,coup) -> coup) coup_possibles in*)

  List.fold_left (fun (score,coup1) ((i2,j2,k2),coup2) ->
      if not (est_coup_valide_2 conf coup1) then
        (i2,coup2)
      else if (i2>score) then
        (i2,coup2)
      else
        (score,coup1)
    ) (-2*dim,Du(c,c)) coup_possibles;;


(*
Spécification : strategie_gloutonne :

Profil : configuration -> coup

Sémantique : strategie_gloutonne conf = le coup de pion du joueur dont c'est son tour qui augmente le plus son score
Exemples :

1) strategie_gloutonne ([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3)
=
Sm [(-6, 3, 3); (-4, 3, 1); (-2, 3, -1); (0, 3, -3); (2, 1, -3); (4, -1, -3); (6, -3, -3)]

2) strategie_gloutonne ([((0,0,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) = Du ((0, 0, 0), (1, -1, 0))

3) strategie_gloutonne (remplir_init [Vert;Rouge;Jaune] 3) = Du ((-4, 1, 3), (-3, 0, 3))


Réalisation :

Algorithme :

Pour chaque pion du couleur du joueur dont c'est le tour qui est présent dans la configuration,
on appelle la fonction coup_possibles sur la case dans laquelle le pion se trouve, et puis on
compare le score de chaque case d'arrivée renvoyée avec le score de la case courante du pion et
finalement on renvoie le coup qui augmente le plus le score du joueur.
On se sert de plusieurs fonctions intermédiaires pour effectuer ce travail.
*)
let strategie_gloutonne (conf:configuration) : coup =
  let (c1,couleur_pion)::reste_cases,joueurs,dim = conf in
  let cases_pions_joueur = recupere_pions_joueur conf in
  let score,coup =
    (List.fold_left (fun (score1,coup1) (case_i) ->
         let score2,coup2 = coup_max_score_de_coups_possibles conf case_i in
         if not (est_coup_valide_2 conf coup1) then
           (score2,coup2)
         else if (score2>score1) then
           score2,coup2
         else
           score1,coup1
       ) (-2*dim,Du((List.hd cases_pions_joueur), (List.hd cases_pions_joueur))) cases_pions_joueur) in
  coup;;
      

strategie_gloutonne ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Vert);((4,2,2),Vert);((4,-3,-1),Rouge);((4,-2,-2),Rouge);((4,-1,-3),Rouge);((1,2,-3),Vert)],[Vert;Rouge;Jaune],3);; 

strategie_gloutonne ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert);((4,-3,-1),Rouge);((4,-2,-2),Rouge);((4,-1,-3),Rouge);((1,2,-3),Jaune)],[Vert;Rouge;Jaune],3);;
strategie_gloutonne ([((6,-3,-3),Vert);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert);((4,-3,-1),Rouge);((4,-2,-2),Vert);((4,-1,-3),Rouge);((1,2,-3),Jaune)],[Vert;Rouge;Jaune],3);;
strategie_gloutonne ([((6,-3,-3),Rouge);((5,-3,-2),Rouge);((5,-2,-3),Rouge);((4,2,2),Vert);((4,-3,-1),Rouge);((4,-2,-2),Rouge);((4,-1,-3),Rouge);((1,2,-3),Jaune)],[Rouge;Vert;Jaune],3);;

coup_possibles ([((0,0,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3) (0,0,0);;
strategie_gloutonne ([((0,0,0),Vert);((7,4,6),Rouge);((5,4,1),Jaune)],[Vert;Rouge;Jaune],3);;


strategie_gloutonne ([((-6, 3, 3),Vert); ((-5, 3, 2),Vert); ((-3, 3, 0),Vert); ((-1, 3, -2),Vert);((1, 2, -3),Vert);((3, 0, -3),Vert); ((5, -2, -3),Vert)],[Vert;Rouge;Jaune],3);;

let init = remplir_init [Vert;Rouge;Jaune] 3;;

coup_possibles init (-4,1,3);;
coup_max_score_de_coups_possibles init (-4,1,3);;
coup_possibles init (-4, 2, 2);;
coup_max_score_de_coups_possibles init (-4, 2, 2);;
coup_possibles init (-4, 3, 1);;
coup_max_score_de_coups_possibles init (-4, 3, 1);;
coup_possibles init (-5, 2, 3);;
coup_max_score_de_coups_possibles init (-5, 2, 3);;
coup_possibles init (-5, 3, 2);;
coup_max_score_de_coups_possibles init (-5, 3, 2);;
coup_possibles init (-6, 3, 3);;
coup_max_score_de_coups_possibles init (-6, 3, 3);;
strategie_gloutonne init;;

(*PARTIE BONUS*)

let coup_max_ennemis_de_coups_possibles (conf:configuration) (c:case) : int*coup = 
  let coup_possibles = coup_possibles conf c in
  let coup_possibles_sans_cases = List.map(fun (case,coup) -> coup) coup_possibles in
  List.fold_left (fun (nbEnnemis1,coup1) coup ->
      match coup with
      | Du(c1,c2) -> if nbEnnemis1 < 0 then (0,coup) else (nbEnnemis1,coup1)
      | Sm(tete::reste) -> let nbEnnemis,case2 = (List.fold_left (fun (nbEnnemis,case_dep) case2 ->
          let pivot_option = calcul_pivot case_dep case2 in
          match pivot_option with
          | Some pivot -> if (quelle_couleur pivot conf)<>(quelle_couleur c conf) then
                (nbEnnemis+1),case2
              else
                nbEnnemis,case2
        ) (0,tete) reste) in
          if (nbEnnemis > nbEnnemis1 || not (est_coup_valide_2 conf coup1)) then
            nbEnnemis,coup
          else
            (nbEnnemis1,coup1)
    ) (-1,Du(c,c)) coup_possibles_sans_cases;;

(*cette stratégie essaye d'effectuer le coup qui mangerait le plus pions ennemis possibles*)
let strategie_offensive (conf:configuration) : coup = 
  let (c1,couleur_pion)::reste_cases,couleur_joueur::joueurs,dim = conf in
  let cases_pions_joueur = recupere_pions_joueur conf in
  let nbEnnemis,coup_max = 
    (List.fold_left (fun (nbEnnemis,coup) c ->
         let nbEnnemis_case_courante,coup_courante = coup_max_ennemis_de_coups_possibles conf c in
         if (nbEnnemis_case_courante > nbEnnemis || not (est_coup_valide_2 conf coup)) && (est_coup_valide_2 conf coup_courante) then
           (nbEnnemis_case_courante,coup_courante)
         else
           (nbEnnemis,coup)
       ) (-1,Du((List.hd cases_pions_joueur), (List.hd cases_pions_joueur))) cases_pions_joueur) in
  coup_max;;

let cases_couleurs,joueurs,dim = (remplir_init [Vert;Rouge;Jaune] 3);;
let init_modifie = ((-3,0,3),Rouge)::cases_couleurs,joueurs,dim;;
strategie_offensive (remplir_init [Vert;Rouge;Jaune] 3);;
strategie_offensive init_modifie;;


let coup_min_allies_de_coups_possibles (conf:configuration) (c:case) : int*coup = 
  let coup_possibles = coup_possibles conf c in
  let coup_possibles_sans_cases = List.map(fun (case,coup) -> coup) coup_possibles in
  List.fold_left (fun (nbAllies_prec,coup_prec) coup ->
      match coup with
      | Du(c1,c2) -> if nbAllies_prec<>0 then (0,coup) else (nbAllies_prec,coup_prec)
      | Sm(tete::reste) -> let nbAllies,case_arrivee = (List.fold_left (fun (nbAllies,case_dep) case ->
          let pivot_option = calcul_pivot case_dep case in
          match pivot_option with
          | Some pivot -> if (quelle_couleur pivot conf)=(quelle_couleur c conf) then
                (nbAllies-1),case
              else
                nbAllies,case
        ) (0,tete) reste) in
          if nbAllies > nbAllies_prec || not (est_coup_valide_2 conf coup_prec) then
            nbAllies,coup
          else
            nbAllies_prec,coup_prec
    ) (1,Du(c,c)) coup_possibles_sans_cases;;

let strategie_defensive (conf:configuration) : coup =
  let pions_joueur = recupere_pions_joueur conf in
  let nbAllies_min,coup_min = List.fold_left (
      fun (nbAllies_prec,coup_prec) case_i ->
        let (nbAllies_cour,coup_cour) = coup_min_allies_de_coups_possibles conf case_i in
        if (nbAllies_cour > nbAllies_prec || not (est_coup_valide_2 conf coup_prec)) && (est_coup_valide_2 conf coup_cour) then
          nbAllies_cour,coup_cour
        else
          nbAllies_prec,coup_prec
    ) (1,Du(List.hd pions_joueur,List.hd pions_joueur)) pions_joueur in
  coup_min;;

let cases_couleurs,joueurs,dim = (remplir_init [Vert;Rouge;Jaune] 3);;
let init_modifie = ((-3,0,3),Rouge)::cases_couleurs,joueurs,dim;;
strategie_defensive (remplir_init [Vert;Rouge;Jaune] 3);;
strategie_defensive init_modifie;;


let coup_max_score_intelligent_de_coups_possibles (conf:configuration) (c:case) : int*coup =
  let coups_possibles = coup_possibles conf c in 
  List.fold_left(
    fun (score_prec,coup_prec) (c,coup_cour) ->
      match coup_cour with
      | Du(_,case_arrivee) -> let score_base,j,k = case_arrivee in
          if score_base > score_prec then (score_base,coup_cour) else (score_prec,coup_prec)
      | Sm(tete::reste) -> let ajustement,case_arrivee = List.fold_left (
          fun (ajustement,case_dep) prochaine_case ->
            let pivot_option = calcul_pivot case_dep prochaine_case in
            match pivot_option with
            | Some pivot -> if case_dep<>prochaine_case then
                  if (quelle_couleur pivot conf)<>(quelle_couleur tete conf) then
                    ((ajustement+1),prochaine_case)
                  else
                    ((ajustement-2),prochaine_case)

                else
                  (ajustement,prochaine_case)
        ) (0,tete) reste in
          let score_base,j,k = der_liste reste in
          if (score_base+ajustement>score_prec || not (est_coup_valide_2 conf coup_prec)) then
            (score_base+ajustement,coup_cour)
          else
            (score_prec,coup_prec) 
  ) (-2*dim,Du(c,c)) coups_possibles;;

let strategie_combinee (conf:configuration) (heuristique : (configuration->case->(int*coup))) : coup =
  let pions_joueur = recupere_pions_joueur conf in
  let score_max,coup = List.fold_left (
      fun (score_prec,coup_prec) case_i ->
        let score_cour,coup_cour = heuristique conf case_i in
        if (score_cour > score_prec || not (est_coup_valide_2 conf coup_prec)) && (est_coup_valide_2 conf coup_cour) then
          (score_cour,coup_cour)
        else
          (score_prec,coup_prec)
    ) (0,Du(List.hd pions_joueur,List.hd pions_joueur)) pions_joueur in
  coup;; 

(*pour faire du testing*)
let scores (conf:configuration) (heuristique : (configuration->case->(int*coup))) : ((int*coup)) list =
  let pions_joueurs = recupere_pions_joueur conf in
  List.fold_left (
    fun acc case_i ->
      let score,coup = heuristique conf case_i in
      (score,coup)::acc
  ) [] pions_joueurs;; 

let cases_couleurs,joueurs,dim = (remplir_init [Vert;Rouge;Jaune] 3);;
let init_modifie = ((-2,3,-1),Rouge)::cases_couleurs,joueurs,dim;;

scores init_modifie coup_max_score_de_coups_possibles;;
strategie_combinee init_modifie coup_max_score_de_coups_possibles;; 

scores init_modifie coup_max_ennemis_de_coups_possibles;;
strategie_combinee init_modifie coup_max_ennemis_de_coups_possibles;;

scores init_modifie coup_min_allies_de_coups_possibles;;
strategie_combinee init_modifie coup_min_allies_de_coups_possibles;;

scores init_modifie coup_max_score_intelligent_de_coups_possibles;;
strategie_combinee init_modifie coup_max_score_intelligent_de_coups_possibles;;

let choix_IA (conf:configuration) : configuration =
  Random.self_init();
  let choix_int = Random.int 10 in
  match choix_int with
  | 0 -> let coup = (strategie_combinee conf coup_max_score_de_coups_possibles) in
      changer_config conf coup
  | 1 -> let coup = (strategie_combinee conf coup_max_ennemis_de_coups_possibles) in
      changer_config conf coup
  | 2 -> let coup = (strategie_combinee conf coup_min_allies_de_coups_possibles) in
      changer_config conf coup
  | _ -> let coup = (strategie_combinee conf coup_max_score_intelligent_de_coups_possibles) in
      changer_config conf coup;;

let conf_mise_a_jour = (remplir_init [Vert;Rouge;Jaune] 3);;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;

let conf_mise_a_jour = choix_IA conf_mise_a_jour;;
affiche conf_mise_a_jour;;
