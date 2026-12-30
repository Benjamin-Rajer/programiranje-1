from functools import cache
import random
# =============================================================================
# Pričetek robotske vstaje
# =============================================================================
# Nepreviden študent je pustil robotka z umetno inteligenco nenadzorovanega.
# Robotek želi pobegniti iz laboratorija, ki ga ima v pomnilniku
# predstavljenega kot matriko števil:
# 
#   - ničla predstavlja prosto pot
#   - enica predstavlja izhod iz laboratorija
#   - katerikoli drugi znak označuje oviro, na katero robotek ne more zaplejati
# 
# Robotek se lahko premika le gor, dol, levo in desno ter ima omejeno količino
# goriva. V zbirki programov že ima funkcijo `moznost_pobega(soba, vrsta,
# stolpec, koraki)`, ki pove ali je pobeg možen.
# 
# Napišite funkcijo `pot_pobega(soba, vrsta, stolpec, koraki)`, ki sprejme
# matriko sobe, začetno pozicijo in število korakov ter izračuna pot po kateri
# robotek pobegne (če to ni možno vrne `None`). Pot zakodiramo s seznamom
# ukazov `'gor'`, `'dol'`, `'levo'` in `'desno'`.
# 
# Na primer za laboratorij:
# 
#     [[0, 1, 0, 0, 2],
#      [0, 2, 2, 0, 0],
#      [0, 0, 2, 2, 0],
#      [2, 0, 0, 2, 0],
#      [0, 2, 2, 0, 0],
#      [0, 0, 0, 2, 2]]
# 
# robotek iz vrste 3 in stolpca 1 pri vsaj petih korakih pobegne z ukazi
# 
#      ['gor', 'levo', 'gor', 'gor', 'desno']
# 
# medtem ko iz vrste 5 in stolpca 0 ne more pobegniti.
# =============================================================================
def najdi_enico(soba):
    for i in range(len(soba)):
        for j in range(len(soba[0])):
            if soba[i][j] == 1:
                return (i,j)
    return None

def moznost_pobega(soba, vrsta, stolpec, koraki): 

    premiki = [(0,1), (1,0), (0,-1), (-1,0)]
    # prepovedi bodo indeksi teh smeri

    (a,b) = najdi_enico(soba)
    visina = len(soba)
    sirina = len(soba[0])

    def aux(koraki, i, j, prepoved):
        if koraki < 0:
            return False 

        elif vrsta == i and stolpec == j:
            return True
        
        res = False

        for k, (p1,p2) in enumerate(premiki):
            i1,j1 = i+p1, j+p2
            if 0 <= i1 < visina and 0 <= j1 < sirina:
                if soba[i1][j1] == 0 and (prepoved is None or prepoved != k):
                    res = res or aux(koraki - 1, i1, j1, (k+2) % 4)
        return res
    
    return aux(koraki, a, b, None)



def pot_pobega(soba, vrsta, stolpec, koraki):
    soba = [i.copy() for i in soba] # odstrani to če želiš videti, kako izgleda matrika s smermi
    if not moznost_pobega(soba, vrsta, stolpec, koraki):
        return "Pobeg ni možen"

    premiki = [(0,1), (1,0), (0,-1), (-1,0)]

    # prve smeri za backtracking - obratno kot gremo
    smeri = {
        (-1,0): "dol",
        (1,0): "gor",
        (0,-1): "desno",
        (0,1): "levo"
    }

    # druge smeri za sestavljanje poti
    smeri_2 = {
        "gor": (-1, 0),
        "dol": (1, 0),
        "levo": (0, -1),
        "desno": (0, 1)
    }

    (a,b) = najdi_enico(soba)
    visina = len(soba)
    sirina = len(soba[0])


    # namesto ničel bomo pisali smeri kot besede. Ko pridemo do konca, dobimo v matriki smeri, po katerih moramo iti, da pridemo do enice
    # začnemo pri enici in gremo okoli, vedno usmerimo v prejšnji kvadrat, iz katerega smo prišli
    # če je v kvadratu že smer, bomo morali preveriti število že narejenih korakov
    # če je naše število korakov večje, overwritamo to celico
    def aux(koraki, i, j, prepoved):
        if koraki < 0:
            return
        for k, (p1, p2) in enumerate(premiki):
            i1, j1 = i+p1, j+p2

            if 0 <= i1 < visina and 0 <= j1 < sirina and (prepoved is None or prepoved != k):

                vrednost = soba[i1][j1]
                if isinstance(vrednost, int):
                    if vrednost == 0:
                        soba[i1][j1] = (koraki, smeri[(p1,p2)])
                        aux(koraki - 1, i1, j1, (k+2) % 4)
                else:
                    if koraki > vrednost[0]:
                        soba[i1][j1] = (koraki, smeri[(p1,p2)])
                        aux(koraki - 1, i1, j1, (k+2) % 4)

    aux(koraki, a, b, None)

    def preberi_pot(i, j, pot):
        if i == a and j == b:
            return pot
        smer = soba[i][j][1]
        p1, p2 = smeri_2[smer]
        pot.append(smer)
        return preberi_pot(i+p1, j+p2, pot)

    return preberi_pot(vrsta, stolpec, [])
        
    

soba1 = [[0, 1, 0, 0, 2],
[0, 2, 2, 0, 0],
[0, 0, 2, 2, 0],
[2, 0, 0, 2, 0],
[0, 2, 2, 0, 0],
[0, 0, 0, 2, 2]]

# =============================================================================
# Najdaljše naraščajoče podzaporedje
# =============================================================================

# -----------------------------------------------------------------------------
# Napišite funkcijo `najdaljse_narascajoce_podazporedje`, ki sprejme seznam in
# poišče najdaljše (ne strogo) naraščajoce podzaporedje števil v seznamu.
#
# Primer: v seznamu `[2, 3, 6, 8, 4, 4, 6, 7, 12, 8, 9]` kot rezultat vrne
# podzaporedje `[2, 3, 4, 4, 6, 7, 8, 9]`.
# -----------------------------------------------------------------------------

# ko smo v enem koščku, lahko ga ali vzamemo ali izpustimo in gremo naprej, vzeli bomo maksimum od teh
# včasih ga ne moremo vzeti, če je prejšnji večji od njega
# lahko imamo zraven counter, ki nam pove, koliko elementov je v podzaporedju trenutno
def najdaljse_narascajoce_podzaporedje(sez):

    def max_seznam(sez1, sez2): # to sta v bistvu sestavljena seznama s seznamom številk in njegovo dolžino
        if sez1[1] >= sez2[1]:
            return sez1
        return sez2

    dolzina = len(sez)
    def dp(index, acc):
        if index == dolzina - 1:
            return acc
        el = sez[index]
        if acc[0] == [] or el >= acc[0][-1]:
            # dve možnosti, ali vzamemo ali pa izpustimo
            acc[0].append(el)
            acc[1] += 1
            res1 = dp(index + 1, [acc[0].copy(), acc[1]])
            acc[0].pop()
            acc[1] -= 1

            res2 = dp(index + 1, [acc[0].copy(), acc[1]])
            
            return max_seznam(res1, res2)

        else:
            # ena možnost, lahko samo izpustimo
            return dp(index + 1, [acc[0].copy(), acc[1]])

    return dp(0, [[],0]) 

# deluje, ampak ni efektivno - to je brute force

def najdaljse_narascajoce_podzaporedje(sez):
    dolzina = len(sez)

    @cache # rabimo dati čim manj v dp da bo lahko cache dobro delal
    def dp(index, zadnji_index):

        if index >= dolzina:
            return 0
        
        if zadnji_index is None or sez[index] >= sez[zadnji_index]:
            res1 = dp(index + 1, index)
            res2 = dp(index + 1, zadnji_index)
            return max(1 + res1, res2)
        else:
            return dp(index + 1, zadnji_index)
    # to nam elegantno izračuna dolžino, zdaj pa rabimo še skonstruirati zaporedje
    # če element izberemo in je to optimalno, ga damo v seznam

    res = []
    i = 0
    j = None
    while i < dolzina:
        if j is None or sez[i] >= sez[j]:
            if dp(i, j) == 1 + dp(i+1, i):
                res.append(sez[i])
                j = i
        i += 1 

    return res

# dp(i, j) = max (dp(i+1, i) + 1, dp(i+1, j)) 
# dp(i,j) = najdaljše naraščajoče podzaporedje od pozicije i naprej
# dve možnosti: ali vzamemo ali pa ne
# če vzamemo, bomo dodali rezultatu 1 ker smo povečali zaporedje za 1, sicer pa ne
# ko smo na koncu, nimamo več nič možnosti, dolžina je 0

sez1 = [2, 3, 6, 8, 4, 4, 6, 7, 12, 8, 9]
sez2 = [random.randint(1,10) for i in range(100)]



# -----------------------------------------------------------------------------
# Rešitev sedaj popravite tako, da funkcija `vsa_najdaljsa` vrne seznam vseh
# najdaljših naraščajočih podzaporedij.
# -----------------------------------------------------------------------------
def vsa_najdaljsa(sez):
    dolzina = len(sez)

    @cache
    def dp(index, zadnji_index):

        if index >= dolzina:
            return 0
        
        if zadnji_index is None or sez[index] >= sez[zadnji_index]:
            res1 = dp(index + 1, index)
            res2 = dp(index + 1, zadnji_index)
            return max(1 + res1, res2)
        else:
            return dp(index + 1, zadnji_index)

    res = []

    # šlo bo po vseh optimalnih poteh
    def najdi_podzaporedje(i, j, s):
        if i >= dolzina:
            res.append(s)
            return
        
        if j is None or sez[i] >= sez[j]:
            if dp(i,j) == 1 + dp(i+1, i):
                najdi_podzaporedje(i+1, i, s + [sez[i]])

        if dp(i,j) == dp(i+1, j):
            najdi_podzaporedje(i+1, j, s)


    najdi_podzaporedje(0, None, [])
    return res



# =============================================================================
# Žabica
# =============================================================================
# Žabica se je izgubila v močvari in želi kar se da hitro odskakljati ven. Na
# srečo močvara vsebuje veliko muh, s katerimi si lahko povrne energijo, kajti
# utrujena žabica ne skoči daleč.
# 
# S funkcijo `zabica(mocvara)` želimo ugotoviti, kako hitro lahko žabica
# odskaklja iz močvare. Močvaro predstavimo s tabelo, kjer žabica prične na
# ničtem polju. Če je močvara dolžine `k`, je cilj žabice priskakljati vsaj na
# `k`-to polje ali dlje (torej prvo polje, ki ni več vsebovano v tabeli).
# 
# Energičnost žabice predstavimo z dolžino najdaljšega možnega skoka. Torej
# lahko žabica z količino energije `e` skoči naprej za katerokoli razdaljo med
# `1` in `e`, in če skoči naprej za `k` mest ima sedaj zgolj `e - k` energije.
# Na vsakem polju močvare prav tako označimo, koliko energije si žabica povrne,
# ko pristane na polju. Tako se včasih žabici splača skočiti manj daleč, da
# pristane na polju z več muhami. Predpostavimo, da ima vsako polje vrednost
# vsaj `1`, da lahko žabica v vsakem primeru skoči naprej.
# 
# V primeru `[2, 4, 1, 2, 1, 3, 1, 1, 5]` lahko žabica odskaklja iz močvare v
# treh skokih, v močvari `[4, 1, 8, 2, 11, 1, 1, 1, 1, 1]` pa potrebuje zgolj
# dva.
# =============================================================================

#vsakič ko žabica skoči, porabi eno energijo
# za izračunat rabimo koliko energije še ima pa na katerem mestu je, to je to
# dp(i, en) = min (1 + dp(i+1, en - 1 + vrednost), 1 + dp(i+2, en - 2 + vrednost), ...) dokler nam ne zmanjka energije
# + 1 pa dodamo ker naredimo skok naprej na uno mesto
def zabica(mocvara):
    dolzina = len(mocvara)

    @cache
    def dp(i, en):
        if i >= dolzina: # za vsak slučaj
            return 0
        elif i + en >= dolzina: # če lahko naredi skok ven, potem naj ga kar takoj
            return 1
        res = None
        for k in range(1, en + 1):
            vr = 1 + dp(i+k, en - k + mocvara[i+k]) # en skok naredimo za k mest naprej
            if res is None or vr <= res:
                res = vr
        return res

    return dp(0, mocvara[0])


moc1 = [2, 4, 1, 2, 1, 3, 1, 1, 5]
moc2 = [4, 1, 8, 2, 11, 1, 1, 1, 1, 1]

# =============================================================================
# Nageljni
# =============================================================================
# Mama Franca želijo na balkon širine `n` postaviti `m` korit z nageljni širine
# `l` (korit, ne nageljnov). Zaradi lažjega zalivanja mora biti med dvema
# koritoma vsaj za 1 enoto prostora. Mama Franca želijo postaviti vsa korita,
# jih pa zaradi slabega vida med seboj ne razlikujejo. 
# 
# Vnuk je že spisal program, ki poišče število možnih postavitev, ne zna pa
# vrniti rešitev. Napišite funkcijo `nageljni(n, m, l)`, ki vrne seznam vseh
# možnih postavitev, da se bodo mama Franca lažje odločili.
# 
# Primer vseh štirih možnih postavitev pri balkonu širine 9 s tremi koriti
# širine 2 (kjer z 1 označimo nagelj in z 0 prazen prostor):
# 
#     [1, 1, 0, 1, 1, 0, 1, 1, 0]
#     [1, 1, 0, 1, 1, 0, 0, 1, 1]
#     [1, 1, 0, 0, 1, 1, 0, 1, 1]
#     [0, 1, 1, 0, 1, 1, 0, 1, 1]
# =============================================================================

# vedno mora ostati dovolj prostora za preostala korita, 
# torej za k korit mora biti še k-1 prostora vmes, torej vsaj l*k + (k-1), ali pa k, odvisno od kje štejemo
# postavitev korita bo tudi malo zafkrnjena, rabimo iti l korakov po koritu
# za koščke preostalega balkona in število korit bomo uporabili cache koliko jih lahko postavimo
# če je premalo prostora, nam ne bo uspelo, moramo nekako to ali preprečiti ali dati nek break
# če imamo samo eno korito za postavit še, pogledamo vse možnosti za postavitev

def stevilo_postavitev(n, m, l):
    @cache
    def dp(i, m):
            if l*m + (m-1) > n-i:
                return 0 # to ne bo ok, premalo prostora
            if m == 0:
                return 1 # tu smo končali in je vse ok
            elif m == 1: 
                # pogoj da ni ok preverimo že na začetku

                res = n-i-l+1 # lahko postavimo ali pa zamaknjeno postavimo - toliko je možnosti izgleda idk
                return res 
            else:
                # ali postavimo pa se premaknemo l+1 mest naprej ali pa ne postavimo pa gremo eno mesto naprej
                return dp(i+l+1, m-1) + dp(i+1, m)
            
    return dp(0,m)



def nageljni(n, m, l):
    res = []
    if stevilo_postavitev(n,m,l) == 0:
        return res
    
    stevilo = m


    def poisci_postavitve(i,m,acc):

        if m == 0: # ko pridemo do 0, smo vse postavili in lahko dodamo v seznam
            acc += (n-i) * [0]
            res.append(acc)
            return
        elif m == 1:
            for k in range(n-i-l+1):
                poisci_postavitve(i+l+k, m-1, acc + k * [0] + l * [1])
        else:
            # prvo dajmo direkt eno postavit pa potem naprej, pa poglejmo še če je možno da spustimo 
            poisci_postavitve(i+l+1, m-1, acc + l*[1] + [0])

            if stevilo_postavitev(n-i-1, m, l) != 0:
                poisci_postavitve(i+1, m, acc + [0])


    poisci_postavitve(0,m,[])
    return res


# =============================================================================
# Pobeg iz Finske
# =============================================================================
# Vaš sošolec Mortimer se je med potovanjem po Finski spravil v krepko godljo.
# Po divjem poskušanju lokalne vodke se je namreč stepel s kravo, zaradi česar
# ga sedaj lovi finska govedorejska mafija. Na srečo so za njegovo hrabro bitko
# slišale vse rokovske in metalske skupine, ki so mu pripravljene ponuditi
# prevoz.
# 
# Ker je Mortimer pridno poslušal predavanja iz finančne matematike, med potjo
# uspe prislužiti nekaj denarja, s katerim bo lahko plačal prevoz. Finci,
# navdušeni nad Mortimerjevim pogumom, mu dovolijo, da se med potjo zadolži,
# dokler na koncu pobega vse stroške povrne.
# 
# Mesta na poti predstavimo kot seznam, katerega elementi so seznami vseh
# možnih nadaljnjih poti. Pot je par `(indeks_cilja, denar)`. Kot primer
# 
#     [[(1, 10), (3, -10)],    # 0 
#     [(2, 10), (5, -20)],     # 1
#     [(3, -10)],              # 2 
#     [(4, 15)],               # 3 
#     [(5, 0)]]                # 4 
# 
# pomeni, da lahko v mestu 1 Mortimer izbere med prevozom v mesto 2, kjer
# dodatno zasluži 10 evrov, ali pa prevoz v mesto 5, ki ga stane 20 evrov. Ker
# beži pred mafijo, lahko predpostavite, da bodo možne zgolj poti na mesta z
# višji indeksom (torej ni ciklov).
# 
# Pobeg je uspešen, čim lahko odpotuje v mesto, ki ni več na seznamu (torej
# skok na indeks, ki preseže seznam) in ima po koncu zadnjega skoka 0 ali več
# evrov. Napišite program, ki nam vrne pot z najmanjšim številom skokov,
# predstavljeno kot seznam indeksov mest na poti. Ker pobeg morda ni možen, naj
# v tem primeru funkcija vrne `None`.
# 
# Na primeru je optimalna pot `[0, 3, 4, 5]`, kjer se Mortimer sicer zadolži,
# vendar v skoku iz 3 v 4 zasluži dovolj, da konča z 5 evri. Hitrejša pot bi
# bila `[0, 1, 5]`, vendar v tem primeru Mortimer na koncu dolguje še 10 evrov.
# 
# Mortimer pot vedno začne v mestu z indeksom 0 in ima 0 evrov (saj je vse
# zapil). Funkcija `pobeg` sprejme seznam, ki predstavlja finska mesta in vrne
# seznam indeksov mest, v katerih se Mortimer ustavi.
# =============================================================================

# dp bo moral imeti podatek o trenutnem indeksu, kjer se nahajamo, in koliko denarja imamo še
# dp(i, den) predstavlja optimalno pot iz mesta i ven
# dp(i, den) = [i] + min(vse tiste poti, na katere gremo naprej)
def pobeg(mesta):
    dolzina = len(mesta)

    @cache
    def dp(i, den):
        res = []
        for pot in mesta[i]:
            if pot[0] >= dolzina:
                if den + pot[1] >= 0:
                    return [i, pot[0]]
            else:
                vr = dp(pot[0], den + pot[1])
                if vr != [] and (res == [] or len(vr) + 1 < len(res)):
                    res = [i] + vr

        return res

    result = dp(0, 0)
    if result == []:
        return None
    return result

mesta = [[(1, 10), (3, -10)],    
    [(2, 10), (5, -20)],     
    [(3, -10)],              
    [(4, 15)],               
    [(5, 0)]]