# DITS_LV: paliekošo koku bojājumi pēc mežizstrādes

R kods paliekošo koku bojājumu lauka datu pārbaudei un analīzei. Bojājumu definīcijas, mainīgie un modeļa forma ir pēc:

> Sirén M., Hyvönen J., Surakka H. 2015. Tree damage in mechanized uneven-aged selection cuttings. *Croatian Journal of Forest Engineering* 36(1): 33–42.

## Datu plūsma

1. Lauka darbinieki aizpilda Google Sheets tabulu [KKC_bojaumi](https://docs.google.com/spreadsheets/d/1B4uYZ2wxVbigK8QS9iSwerZbBMvp_GEEu4z59-MvShM/edit). Tajā ir lapas `Parauglaukumi`, `Koki`, `Bojajumi`, `Celmi`, `Saraksti`, `Parbaude` un `Instrukcija`.
2. Tabulai ir Latvijas reģionālie iestatījumi: decimāldaļu raksta ar komatu (12,5), datumu ievada DD.MM.GGGG. Jau ievadot datus, tabula tos pārbauda: nolaižamie saraksti, skaitļu robežas, kolonna `Pārbaude` katrā rindā un kopsavilkums lapā `Parbaude`.
3. R nolasa datus tieši no Google Sheets saites, vēlreiz tos pārbauda un izveido analīzes matricu (viena rinda ir viens atstātais koks). Tad tiek novērtēts Sirén u.c. (2015) modelis un izveidots mūsu modelis.

## Struktūra

| Fails | Saturs |
|---|---|
| `run_analize.R` | palaiž visu: nolasīšana, pārbaude, matrica, modeļi |
| `R/00_konfig.R` | datu avots (Google Sheets saite vai CSV mape), robežas, sarakstu vērtības, Sirén koeficienti |
| `R/01_nolasit.R` | nolasīšana no Google Sheets (`googlesheets4`) vai CSV |
| `R/02_parbaude.R` | datu pārbaude, kļūdu un brīdinājumu saraksts |
| `R/03_aprekini.R` | koordinātas, ATT, G25, bojājuma pazīmes, analīzes matrica |
| `R/04_modelis.R` | Sirén modeļa AUC uz mūsu datiem, `glmer` modelis |
| `templates/` | tukšas tabulu galvenes (CSV) |
| `data/piemers/` | simulēti piemēra dati struktūras pārbaudei (nav īsti mērījumi) |

## Palaišana

```r
install.packages(c("googlesheets4", "lme4"))
source("run_analize.R")
```

Rezultāti tiek saglabāti mapē `rezultati/`:
- `parbaude.csv` ir kļūdu un brīdinājumu saraksts ar lapu un rindas numuru;
- `analizes_matrica.csv` ir viena rinda katram atstātajam kokam.

Ja gribi strādāt ar piemēra datiem, `R/00_konfig.R` failā nomaini `DATU_AVOTS` uz `"data/piemers"`.

### Savienojums ar Google Sheets

Pirmajā palaišanas reizē `googlesheets4` atvērs pārlūku Google pieteikšanās atļaujai, un pēc tam to atcerēsies. Ja tabula ir koplietota ar iestatījumu "ikviens ar saiti var skatīt", pieteikšanos var izlaist: pirms nolasīšanas izpildi `googlesheets4::gs4_deauth()`.

## Mērījumu koordinātas

- Parauglaukums ir 10 × 20 m: 10 m gar koridora asi un 10 m uz katru pusi no tās.
- GNSS punkts atrodas uz ass parauglaukuma sākumā.
- Leņķi mēra pulksteņrādītāja virzienā 0–359°, 0° ir gar asi parauglaukuma virzienā. Attālumu mēra horizontāli līdz stumbra vai celma centram.

Lokālās koordinātas aprēķina tā:

```
x = s · cos(α)      gar asi, 0..10 m
y = s · sin(α)      no ass, + pa labi, − pa kreisi, −10..10 m
```

Ja mēra no stacijas 2 (punkts uz ass pie 10 m, 0° tajā pašā virzienā), x pieskaita 10 m.

Celmus uzmēra 25 m joslā ap parauglaukumu. Tāpēc katram kokam ir pieejams izcirstais šķērslaukums 25 m rādiusā, kā Sirén u.c. (2015) modelī.

## Analīzes matricas mainīgie

| Mainīgais | Nozīme |
|---|---|
| `ATT` | attālums līdz tuvākajam celmam (izcirstajam kokam), m |
| `G25` | izcirstais šķērslaukums 25 m rādiusā ap koku, m²/ha |
| `N25` | izcirsto koku skaits 25 m rādiusā, gab./ha |
| `d_ass`, `d_mala` | attālums līdz koridora asij un malai, m |
| `BOJ` | 1, ja koks ir bojāts: brūce ≥ 1 cm² uz stumbra vai saknēm, vainaga zudums > 10% (klase ≥ 2) vai nolauzta galotne, nolauzts stumbrs, sasvērums ≥ 10° |
| `BOJ_stumbrs`, `BOJ_saknes`, `BOJ_vainags`, ... | atsevišķi bojājumu veidi |
| `p_siren` | Sirén u.c. (2015) modeļa prognoze |

Sirén u.c. (2015) modelis (3. vienādojums):

```
logit(p) = −0.685 − 0.195·ATT − 0.040·D + 0.117·G25
```

## Pārbaudes

Gan Google Sheets tabula, gan `R/02_parbaude.R` pārbauda:

- vai aizpildīti obligātie lauki;
- vai `pl_id` ir unikāls visos datos. Google Sheets tabulā laukā ievada `cirsmas_id` un `koridors`, bet `pl_nr` un `pl_id` veidojas automātiski (`pl_id` = cirsmas_id-koridors-pl_nr, piemēram 91-23-1-1), un lapās Koki, Bojajumi un Celmi `pl_nr` tiek atlasīts pēc `pl_id`;
- vai koka, bojājuma un celma numuri parauglaukumā neatkārtojas;
- sugu kodus un sarakstu vērtības (vieta, dziļums, cēlonis, jā/nē, vainaga klase);
- skaitļu robežas: D, azimuts 0–359°, koridora_azimuts, attālums, augstumi, brūces izmērs, LKS-92 koordinātas (X_koord 290000–780000, Y_koord 160000–450000);
- vai koks pēc azimuta (mīnus koridora azimuts) un attāluma atrodas parauglaukumā 10 × 20 m un celms 25 m joslā;
- vai bojājums ir piesaistīts kokam no lapas `Koki`, vai stumbra bojājumam norādīts augstums no–līdz un sakņu bojājumam attālums no stumbra;
- vai parauglaukumā ir koki un celmi.

## Piezīmes

- `celms_uz_D()` pagaidām pieņem, ka celma caurmērs ir vienāds ar D 1,3 m augstumā. Lai G25 būtu salīdzināms ar Sirén u.c., te jāievieto celma un krūšaugstuma caurmēra sakarības pēc sugām.
- Piemēra dati mapē `data/piemers/` ir simulēti.
