open Dpll_solver.Dpll

let exemple_3_12 = [[1;2;-3];[2;3];[-1;-2;3];[-1;-3];[1;-2]]
let exemple_7_2 = [[1;-1;-3];[-2;3];[-2]]
let exemple_7_4 = [[1;2;3];[-1;2;3];[3];[1;-2;-3];[-1;-2;-3];[-3]]
let exemple_7_8 = [[1;-2;3];[1;-3];[2;3];[1;-2]]
let systeme = [[-1;2];[1;-2];[1;-3];[1;2;3];[-1;-2]]


let coloriage = [
  [1;2;3];[4;5;6];[7;8;9];[10;11;12];[13;14;15];[16;17;18];
  [19;20;21];[-1;-2];[-1;-3];[-2;-3];[-4;-5];[-4;-6];[-5;-6];
  [-7;-8];[-7;-9];[-8;-9];[-10;-11];[-10;-12];[-11;-12];[-13;-14];
  [-13;-15];[-14;-15];[-16;-17];[-16;-18];[-17;-18];[-19;-20];
  [-19;-21];[-20;-21];[-1;-4];[-2;-5];[-3;-6];[-1;-7];[-2;-8];
  [-3;-9];[-4;-7];[-5;-8];[-6;-9];[-4;-10];[-5;-11];[-6;-12];
  [-7;-10];[-8;-11];[-9;-12];[-7;-13];[-8;-14];[-9;-15];[-7;-16];
  [-8;-17];[-9;-18];[-10;-13];[-11;-14];[-12;-15];[-13;-16];
  [-14;-17];[-15;-18]]



let () = print_string "Test 1 SPLIT:\n"
let () = print_modele (solveur_split (cnf_of_int_list_list systeme))
let () = print_string "Test 2 DPLL :\n"
let () = print_modele (solveur_dpll (cnf_of_int_list_list systeme))
let () = print_string "\n"

let () = print_string "Test 3 SPLIT :\n"
let () = print_modele (solveur_split (cnf_of_int_list_list coloriage))
let () = print_string "Test 4 DPLL:\n"
let () = print_modele (solveur_dpll (cnf_of_int_list_list coloriage))
let () = print_string "\n"

let () = print_string "Test 5 SPLIT :\n"
let () = print_modele(solveur_split (cnf_of_int_list_list(exemple_3_12)))
let () = print_string "Test 6 DPLL :\n"
let () = print_modele(solveur_dpll (cnf_of_int_list_list(exemple_3_12)))
let () = print_string "\n"

let () = print_string "Test 7 SPLIT :\n"
let () = print_modele(solveur_split (cnf_of_int_list_list(exemple_7_2)))
let () = print_string "Test 8 DPLL :\n"
let () = print_modele(solveur_dpll(cnf_of_int_list_list(exemple_7_2)))
let () = print_string "\n"

let () = print_string "Test 9 SPLIT :\n"
let () = print_modele(solveur_split (cnf_of_int_list_list(exemple_7_4)))
let () = print_string "Test 10 DPLL :\n"
let () = print_modele(solveur_dpll (cnf_of_int_list_list(exemple_7_4)))
let () = print_string "\n"

let () = print_string "Test 11 SPLIT :\n"
let () = print_modele(solveur_split (cnf_of_int_list_list(exemple_7_8)))
let () = print_string "Test 12 DPLL :\n"
let () = print_modele(solveur_dpll (cnf_of_int_list_list(exemple_7_8)))
let () = print_string "\n"

let chrono f x =
  let t1 = Sys.time () in
  let res = f x in
  let t2 = Sys.time () in
  Printf.printf "Temps écoulé : %.6fs\n" (t2 -. t1);
  res

let () =
  Printf.printf "==== TESTS DE PERFORMANCE DPLL ====\n";

  Printf.printf "\n>>> Exemple 7_8\n";
  ignore (chrono solveur_dpll (cnf_of_int_list_list exemple_7_8));

  Printf.printf "\n>>> Coloriage (plus gros exemple)\n";
  ignore (chrono solveur_dpll (cnf_of_int_list_list coloriage));

  Printf.printf "\n>>> Test sur fonctions internes\n";
  let formule = cnf_of_int_list_list exemple_7_8 in
  ignore (chrono simplifie(formule) formule);
  ignore (chrono pur formule);
  ignore (chrono unitaire formule);


  Printf.printf "\n==== FIN TESTS ====\n"
