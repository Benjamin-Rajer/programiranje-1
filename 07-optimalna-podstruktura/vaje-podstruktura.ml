(* ========== Vaje 6: Dinamično programiranje  ========== *)


(*----------------------------------------------------------------------------*]
 Požrešna miška se nahaja v zgornjem levem kotu šahovnice. Premikati se sme
 samo za eno polje navzdol ali za eno polje na desno in na koncu mora prispeti
 v desni spodnji kot. Na vsakem polju šahovnice je en sirček. Ti sirčki imajo
 različne (ne-negativne) mase. Miška bi se rada kar se da nažrla, zato jo
 zanima, katero pot naj ubere.

 Funkcija [max_cheese cheese_matrix], ki dobi matriko [cheese_matrix] z masami
 sirčkov in vrne največjo skupno maso, ki jo bo miška požrla, če gre po
 optimalni poti.
 - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 # max_cheese test_matrix;;
 - : int = 13
[*----------------------------------------------------------------------------*)
let max_cheese_old cheese_matrix =
   let visina = Array.length cheese_matrix -1 in
   if visina = -1 then failwith "Prazna matrika" else
   let sirina = Array.length cheese_matrix.(0) -1 in

   (*omejitve:
   i gre od 0 do visina
   j gre od 0 do sirina*)
   let rec aux matrika i j acc =
      let new_acc = matrika.(i).(j) + acc in
      if i = visina && j = sirina then new_acc
      else if i = visina then aux matrika i (j+1) new_acc
      else if j = sirina then aux matrika (i+1) j new_acc
      else max (aux matrika (i+1) j new_acc) (aux matrika i (j+1) new_acc) in
   aux cheese_matrix 0 0 0

(*to sicer deluje, a ni optimalno napisano, da se boljše*)

let max_cheese cheese_matrix = 
   let visina = Array.length cheese_matrix -1 in
   if visina = -1 then failwith "Prazna matrika" else
   let sirina = Array.length cheese_matrix.(0) -1 in

   (*šli bomo od zadaj naprej po navpičnih poteh.
   Ločimo primere:
   če smo čisto na koncu, pustimo vse
   če smo v zadnjem stolpcu, lahko gremo samo dol
   če smo v zadnji vrstici, lahko gremo samo desno
   za ostalo pogledamo max dol in desno in prištejemo*)
   let rec aux mat i j =
      (*if i = visina && j = sirina then aux mat (i-1) j   tegale niti ne rabimo*)
      if j = sirina then 
         begin
            mat.(i).(j) <- mat.(i).(j) + mat.(i+1).(j); 
            if i = 0 then aux mat visina (j-1) else aux mat (i-1) j
         end
      else if i = visina then 
         begin
            mat.(i).(j) <- mat.(i).(j) + mat.(i).(j+1);
            aux mat (i-1) j
         end
      else 
         begin
            mat.(i).(j) <- mat.(i).(j) + max mat.(i+1).(j) mat.(i).(j+1);
            if i = 0 && j = 0 then () else if i = 0 then aux mat visina (j-1) else aux mat (i-1) j 
         end
   in
   aux cheese_matrix (visina -1) sirina;
   cheese_matrix.(0).(0)
   



let test_matrix = 
  [| [| 1 ; 2 ; 0 |];
     [| 2 ; 4 ; 5 |];
     [| 7 ; 0 ; 1 |] |]

let test_matrix_2 = 
  [| [| 0 ; 0 ; 3 |];
     [| 1 ; 2 ; 9 |];
     [| 0 ; 10 ; 1 |] |]

let stopaj f x =
   let zac = Sys.time() in
   let y = f x in
   let kon = Sys.time() in
   let izpis =
      Printf.sprintf "Porabljen čas: %f ms" (1000. *. (kon -. zac))
   in
   print_endline izpis;
   y

(*napisal sem tako, da mi dela random matrike*)
let init_matrix a b f = 
   Array.init a (fun x -> Array.init b (f x)) (*prvi argument f je vrstica, drugi stolpec*)

let random_funkcija a b = Random.int 1000 
let test_matrix_3 = init_matrix 10 10 random_funkcija
(*----------------------------------------------------------------------------*]
 Poleg količine sira, ki jo miška lahko poje, jo zanima tudi točna pot, ki naj
 jo ubere, da bo prišla do ustrezne pojedine.

 Funkcija [optimal_path] naj vrne optimalno pot, ki jo mora miška ubrati, da se
 čim bolj nažre. Ker je takih poti lahko več, lahko funkcija vrne poljubno.
 Pripravite tudi funkcijo [convert_path], ki pot pretvori v seznam tež sirčkov
 na poti.
 - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 # optimal_path test_matrix;;
 - : mouse_direction list = [Right; Down; Right; Down]
 # optimal_path test_matrix |> convert_path test_matrix;;
 - : int list = [1; 2; 4; 5; 1]
[*----------------------------------------------------------------------------*)

type mouse_direction = Down | Right

(*bom definiral še sam en nov tip da bo lažje delati z elementi matrike*)
type 'a element = {value: int; path: 'a list}

(*treba bo uporabiti novo matriko z vrednostmi notri + seznamom poti
seznam poti bo pa vsaj lažje nardit od nazaj naprej ker korake pripenjamo od spredaj*)
let optimal_path matrika =
   let visina = Array.length matrika -1 in
   if visina = -1 then failwith "Prazna matrika" else
   let sirina = Array.length matrika.(0) -1 in
   let matrika_poti = init_matrix (visina +1) (sirina +1) (fun a b -> {value = 0; path = []}) in

   let rec aux mat nova_mat i j = 

      let nov_element smer naslednji =
         {value = mat.(i).(j) + naslednji.value; path = smer :: naslednji.path} in

      (*probajmo to še z match statementom napisati*)
      match (i, j) with
      |(i, j) when i = visina && j = sirina -> nova_mat.(i).(j) <- {value = mat.(i).(j); path = []}; aux mat nova_mat (i-1) j
      |(i, j) when j = sirina -> 
         begin
            nova_mat.(i).(j) <- nov_element Down nova_mat.(i+1).(j);
            if i = 0 then aux mat nova_mat visina (j-1) else aux mat nova_mat (i-1) j
         end
      |(i, j) when i = visina -> 
         begin
            nova_mat.(i).(j) <- nov_element Right nova_mat.(i).(j+1);
            aux mat nova_mat (i-1) j
         end
      | _ ->
         begin
            (*poti raje gredo navpično kot vodoravno - najbolj nizka možna pot bo naša rešitev*)
            if nova_mat.(i+1).(j).value >= nova_mat.(i).(j+1).value then 
               nova_mat.(i).(j) <- nov_element Down nova_mat.(i+1).(j)
            else
               nova_mat.(i).(j) <- nov_element Right nova_mat.(i).(j+1);
            
            if i = 0 && j = 0 then () else if i = 0 then aux mat nova_mat visina (j-1) else aux mat nova_mat (i-1) j 
         end in
   aux matrika matrika_poti visina sirina;
   let pot = matrika_poti.(0).(0).path in
   pot
(*to funkcijo bi lahko še izboljšali tako, da bi v vsakem elementu matrike shranili samo, 
kateri korak naj naredi naprej, namesto da imamo poln seznam poti na začetku.
Potem bi traversali po matriki in zbirali skupaj te poti. *)

let convert_path matrika pot =
   let rec aux mat pot acc i j =
      let vr = mat.(i).(j) in
      let acc' = vr::acc in
      match pot with
      | [] -> List.rev acc'
      | x::xs -> if x = Right then aux mat xs acc' i (j+1) else aux mat xs acc' (i+1) j
   in
   aux matrika pot [] 0 0



(*----------------------------------------------------------------------------*]
 Rešujemo problem sestavljanja alternirajoče obarvanih stolpov. Imamo štiri
 različne tipe gradnikov, dva modra in dva rdeča. Modri gradniki so višin 2 in
 3, rdeči pa višin 1 in 2.

 Funkcija [alternating_towers] za podano višino vrne število različnih stolpov
 dane višine, ki jih lahko zgradimo z našimi gradniki, kjer se barva gradnikov
 v stolpu izmenjuje (rdeč na modrem, moder na rdečem itd.). Začnemo z gradnikom
 poljubne barve.

 Namig: Uporabi medsebojno rekurzivni pomožni funkciji z ukazom [and].
 - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 # alternating_towers 10;;
 - : int = 35
[*----------------------------------------------------------------------------*)

(*Razdelimo problem na manjše koščke. Pogledamo primere, ko na dno damo R1, R2, M2, M3.
Potem pa pogledamo, koliko je možnosti za preostanek, s tem da moramo paziti, s katero barvo bomo začeli.
Za efektivnost bomo gradili od zgoraj navzdol oz od manjših številk k večjim, da se ne ponavljajo zadeve.
Začetni pogoji: 
1: R1
2: R2 ali M2
3: M2 R1, R1 M2 ali M3*)

let alternating_towers visina =
   let rec rdeca vis =
      if vis <= 0 then 0 else if vis = 1 || vis = 2 then 1 else
      modra (vis-1) + modra (vis-2)
   and modra vis = 
      if vis <= 0 || vis = 1 then 0 else if vis = 2 then 1 else if vis = 3 then 2 else 
      rdeca(vis-2) + rdeca(vis-3) in
   rdeca visina + modra visina
(*tole je neefektiven algoritem, iste primere računamo večkrat*)


(*----------------------------------------------------------------------------*]
 Izračunali smo število stolpov, a naše vrle gradbince sedaj zanima točna
 konfiguracija. Da ne pride do napak pri sestavljanju, bomo stolpe predstavili
 kar kot naštevne tipe. 

 Stolp posamezne barve so temelji (Bottom), ali pa kot glava bloka pripadajoče
 barve in preostanek, ki je stolp nasprotne barve.

 Definirajte funkcijo [enumerate_towers], ki vrne seznam vseh stolpov podane
 dolžine. Stolpe lahko vrne v poljubnem vrstnem redu. Funkcija naj hitro (in
 brez) prekoračitve sklada deluje vsaj do višine 20.
 - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 # enumerate_towers 4;;
 - : tower list = 
    [Red (TopRed (Red2, TopBlue (Blue2, RedBottom)));
     Red (TopRed (Red1, TopBlue (Blue3, RedBottom)));
     Red (TopRed (Red1, TopBlue (Blue2, TopRed (Red1, BlueBottom))));
     Blue (TopBlue (Blue3, TopRed (Red1, BlueBottom)));
     Blue (TopBlue (Blue2, TopRed (Red2, BlueBottom)))]
[*----------------------------------------------------------------------------*)


type blue_block = Blue3 | Blue2
type red_block = Red2 | Red1

type red_tower = TopRed of red_block * blue_tower | RedBottom
and blue_tower = TopBlue of blue_block * red_tower | BlueBottom

type tower = Red of red_tower | Blue of blue_tower

let enumerate_towers visina =
   (*pot bomo začeli z BlueBottom in RedBottom - 4 možnosti sicer, ampak v bistvu ne*)
   let rec red vis pot = (*na tej točki ima pot najvišjo modro, je blue_tower*)
      if vis = 0 then [Blue(pot)] else if vis < 0 then [] (*YESSSS*) else
         blue (vis-1) (TopRed(Red1, pot)) @ blue (vis-2) (TopRed(Red2, pot))
   
   and blue vis pot =
      if vis = 0 then [Red(pot)] else if vis < 0 then [] else
         red (vis-2) (TopBlue(Blue2, pot)) @ red (vis-3) (TopBlue(Blue3, pot)) in
   red visina BlueBottom @ blue visina RedBottom 
   (*začnemo z recimo red in BlueBottom, a lahko končamo v red ali blue - zato bomo dobili vse možnosti:
   lahko Red(....BlueBottom) ali Blue(....BlueBottom)*)
   

(*----------------------------------------------------------------------------*]
 Vdrli ste v tovarno čokolade in sedaj stojite pred stalažo kjer so ena ob
 drugi naložene najboljše slaščice. Želite si pojesti čim več sladkorja, a
 hkrati poskrbeti, da vas ob pregledu tovarne ne odkrijejo. Da vas pri rednem
 pregledu ne odkrijejo, mora biti razdalija med dvema zaporednima slaščicama,
 ki ju pojeste vsaj `k`.

 Napišite funkcijo [ham_ham], ki sprejme seznam naravnih števil dolžine `n`, ki
 predstavljajo količino sladkorja v slaščicah v stalaži in parameter `k`,
 najmanjšo razdalijo med dvema slaščicama, ki ju še lahko varno pojeste.
 Funkcija naj vrne seznam zastavic `bool`, kjer je `i`-ti prižgan natanko tedaj
 ko v optimalni požrtiji pojemo `i`-to slaščico.

 - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 # ham_ham test_shelf 1;;
 - : bool list = [false; true; false; true; false; true; false; true; false]
 # ham_ham test_shelf 2;;
 - : bool list = [false; true; false; false; false; true; false; false; false]
[*----------------------------------------------------------------------------*)

(*razdalja med sladkarijami mora biti vsaj k - lahko pogledamo, koliko dobimo optimalno, če začnemo pri vsaki
+ še zraven skoke ki smo jih naredili za to optimalno pot, potem pa po skokih vžgemo te true-je.
Tudi tukaj bomo večkrat eno in isto stvar računali tako da se da še zagotovo to izboljšati*)

(*lahko pa gremo od zadaj naprej pa gledamo, kateri vsi lahko skočijo nanj in potem pogledamo, kaj je max od tega*)
let ham_ham sez razd =
   let arr = Array.of_list sez in
   let dolz = Array.length arr -1 in

   (*poti za en element*)
   let rec pot acc i =
      let (a, sez_i) = acc in
      let vr = arr.(i) in 
      let acc' = (if vr > 0 then (a + vr, i :: sez_i) else acc) in
      if i + razd + 1 > dolz then acc' else
      
      let rec make_sez j =
         match j with
         | j when j > dolz -> []
         | _ -> pot acc' j :: make_sez (j+1)
      in

      let rec najdi_max sez acc =
         match sez with
         | [] -> acc
         | (x,y)::xs ->
            let (b, c) = acc in
            if x > b then najdi_max xs (x,y) else najdi_max xs acc
      in

      let poti = make_sez (i + razd + 1) in
      najdi_max poti acc in
   
   let vrednosti = Array.mapi (fun i x -> pot (0, []) i) arr in
   let (_, max_i) = Array.fold_left (fun (a, b) (c, d) -> if a > c then (a, b) else (c, d)) (0, []) vrednosti in
   let bool_arr = Array.make (dolz+1) false in
   let rec dodaj_true sez = 
      match sez with
      | [] -> ()
      | x::xs -> bool_arr.(x) <- true; dodaj_true xs in
   dodaj_true max_i; Array.to_list bool_arr





(*lahko bi probal še od zadaj naprej*)

let test_shelf = [1;2;-5;3;7;19;-30;1;0]
let test_shelf_2 = [1;2]