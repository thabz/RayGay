# Eiffeltårnet i RayGay

Én enhed er én meter. Y er lodret, og origo ligger på jorden midt mellem
benene. +Z vender mod Trocadéro. Set fra +Z ligger vestpillen til højre.
Alle dele genereres i Scheme. Der bruges hverken eksterne modeller eller
billedteksturer. Navnene er ekstruderede bogstaver fra RayGays egen
`scenes/HelveticaBold.ttf`. Kør scenerne fra `scenes`, så fonten kan findes.

## Kørsel

Byg fra roden af dette checkout. Ældre binærfiler mangler understøttelse
af en liste i `make-bound` og af det ortografiske kamera.

```sh
cmake -S . -B build-eiffel -DCMAKE_BUILD_TYPE=Release
cmake --build build-eiffel --target raygay -j 6
ctest --test-dir build-eiffel -R eiffel-geometry --output-on-failure
(cd scenes && ../build-eiffel/raygay eiffel-tower.scm ../build-eiffel/tower.png)
LEVEL=draft SAMPLES=1 SCALE=.5 scripts/render-eiffel.sh 1 2
scripts/render-eiffel.sh
```

Scriptet skriver som standard til `build-eiffel/views`. Brug `OUTPUT` til en
anden mappe og `RAYGAY` til en anden binærfil. Uden numre køres alle ti
kameraer. De er samlet i [eiffel-views.scm](../../eiffel-views.scm).

| Nummer | Motiv |
|---|---|
| 1 | Hele tårnet i trekvartperspektiv |
| 2 | Parallelprojektion med et 180 m bredt billedfelt |
| 3 | Lodret op gennem lysgården |
| 4 | Bue, vifter, spiraler og gitterdrager |
| 5 | Første etages underside |
| 6 | Samling ved kote 17,40 m |
| 7 | Overgangen fra separate ben til fælles skaft |
| 8 | Campanile, tekniske platforme og antenne |
| 9 | Den forgyldte navnefrise |
| 10 | En gitterstang i panel 15 med fire vinkeljern |

## Indlæsning i en anden scene

```scheme
(load "lib/raygay.scm")
(load "lib/objects/eiffel-tower/tower.scm")
(define paris (make-eiffel-tower 'ultra))
(add-to-scene (rotate paris y-axis 15))
```

Konstruktøren returnerer én instans. Kamera, baggrund, terræn, lys og
billedstørrelse tilhører den kaldende scene. `make-eiffel-structure` giver
en separat studieversion med flagstang til 312 m og uden nutidig
besøgsindretning eller antenner. Den er ikke en komplet 1889-scene.
Begge konstruktører accepterer de samme tre niveauer.

- `draft` bruger enkle tværsnit og færre segmenter i buerne.
- `detailed` genererer de sammensatte profiler, gitterstænger, etagebjælker,
  glas, trapper, elevatorer og større knudeplader.
- `ultra` tilføjer nittehoveder, vinkelbeslag, spiraler, sprosser, balustre,
  bogstaver og småinstallationer. Hele objektet er med i alle billedudsnit.

## Kilder og målemetode

Hovedkilden er Gustave Eiffel, [La Tour de trois cents mètres](https://doi.org/10.3931/e-rara-28271),
1900, [tegningsatlas](https://www.e-rara.ch/zut/content/titleinfo/8976346).
[IIIF-manifestet](https://www.e-rara.ch/i3f/v20/8976346/manifest) knytter
planchenumre til scanninger. Brug planchenumrene, da [PDF-filen](https://www.e-rara.ch/zut/download/pdf/8976346)
også indeholder omslag og ubetegnede blade.

| Målepunkt | Værdi i modellen | Grundlag |
|---|---|---|
| Grundplan, sokkel, nutidig og oprindelig højde | 125 m, 25 m, 330 m, 312 m | [Officielle kontrolmål](https://www.toureiffel.paris/fr/le-monument/chiffres-cle) |
| Terræn og lejecentre | 0 og 2,50 m | [I](https://www.e-rara.ch/i3f/v20/8976362/full/full/0/default.jpg), 33,50 og 36,00 m i atlas |
| Dæk | 57,63 / 115,73 / 276,13 m | I og [XXXI](https://www.e-rara.ch/i3f/v20/8976398/full/full/0/default.jpg), koter 91,13 / 149,23 / 309,63 minus 33,50 |
| Dækkenes ydermål | 70,695 / 37,63 / 18,65 m | I, *Côté extérieur*. Ved tredje etage er dragerens bredde 16,50 m på XXXI |
| Fri højde under bue | 39,40 m | I, *Hauteur sous clef* |
| Mellemplatform | 195,93 m | VIII og XXXI, kote 229,43 |
| Øvre terrasse | 300,515 m | I, kote 334,015 i studieversionen |

### Bæreværk

- [dimensions.scm](dimensions.scm) har ét nederste knudepunkt og 29
  panelafslutninger. En række angiver Y, ydre akse, indre akse, mønster og
  antal småfag. De to akser er afstande til tårnets midterplan. Eksempelvis
  giver 71,427 m fri akseafstand og 15,10 m benbredde på XXXI
  35,7135 og 50,8135 m. Ved panel 18 samles de indre akser.
  Højderne ved panel 19–28 er afrundede aflæsninger af delmålene,
  tilpasset afslutningen ved 264,85 m. De fine decimaler i tabellen
  angiver beregnede halvafstande og siger intet om byggetolerancer.
- [VII](https://www.e-rara.ch/i3f/v20/8976368/full/full/0/default.jpg),
  VIII og XII–XV viser forskellene mellem stjernefagene, de delte fag,
  etagebælterne og de parvise kryds. XXXI viser overgangen fra fire til
  tre hovedprofiler pr. ben og siden til otte profiler i hele tværsnittet.
  De inderste forbindelser er fortolket ud fra disse snit.
- XXXI, *Barres de treillis*, angiver 800 mm kvadrat for panel 1–9
  og 500 mm for 12–28. Vinkeljernene i `et-angles` følger tabellens
  benmål og tykkelser. Panel 5, 10 og 11 har særskilte dragere.
  [trellis.scm](trellis.scm) danner fire sider i en lokal ramme.
  [profiles.scm](profiles.scm) bruger princippet fra snit I–XXVIII
  med lagdelte plader, vinkeljern, udstående ribber og hule kasser.
  Pladelag og tykkelser for flere snit er samlet i familier.
- II–VI viser fundamenter, lejer og trækstænger. Den nedgravede del er
  forenklet til fire ens blokke med individuelle lejer. Dybden 4 m,
  lejernes størrelser og boltenes placering er skøn. De forskellige
  jordlag, sænkekasser og montagedonkrafte er ikke gengivet.
- IX, fig. 10–17, er forlæg for de udskårne knudeplader. IX–XI viser
  samlinger, lasker og flangeopbygning. Afstande mellem nitter, normalt
  120 mm i lige rækker, hovedradier på 17–21 mm, antallet af småfag og
  placering af stikplader er skøn. Optællingen `et-head-count` tæller
  genererede hoveder med alle instanser. I denne version er der 1.594.274
  på niveauet `ultra`. Optællingen omfatter begge sider af visse samlinger.
  Den dokumenterer ikke alle de 2,5 millioner gennemgående nitter i
  [tårnets opgørelse](https://www.toureiffel.paris/fr/le-monument/chiffres-cle).
- [XI](https://www.e-rara.ch/i3f/v20/8976372/full/full/0/default.jpg),
  fig. 1–2, og VII fig. 1 viser de to bueflader, radier, vifter og snirkler.
  Buerne er approksimeret i lodret projektion med 96 rette delstykker
  og samme hældning som nederste ben. Båndmål 2,55 m, dybde 6,8 m,
  spiralform og ornamentdeling er skøn. Den frie højde er målt med en stråle.
- XVI–XIX ligger til grund for dæk, lysgård og gallerier, XX–XXIII for
  skrå føringer, XXVIII for trappeløb og repos. De historiske elevatorer
  er siden ombygget. Føringer, kabiner, trappevendinger og kabelveje er
  forenklede og er ikke kontrolleret for bevægelsesfrihed.

### Nuværende udseende

Fotografierne [opstalt og antenne](https://commons.wikimedia.org/wiki/File:Tour_Eiffel_Wikimedia_Commons_(cropped).jpg),
[undersiden](https://commons.wikimedia.org/wiki/File:Sous_la_Tour_Eiffel_1.jpg)
og [elevatorvognene](https://commons.wikimedia.org/wiki/File:EiffelLifts.jpg)
er visuelle referencer. De indgår ikke som billeddata i scenen.
[SETEs oversigt over navnene](https://www.toureiffel.paris/themes/custom/tour_eiffel/assets/Fiches/FR/09_inventions.pdf)
er brugt til de fire grupper på 18. Typografi og bogstavafstand er tilpasset.
[Adgangsbeskrivelsen](https://www.toureiffel.paris/sites/default/files/2026-03/registre_accessibilite_mars2026.pdf)
placerer publikumsstien i sydpillen. Den aktuelle antenneopbygning,
platformenes nyere beklædning, pavilloner, teknik, farver og glans er
fotobaserede skøn. De midlertidige arbejdsnet på fotografiet er udeladt.

Alle øvrige mål uden angivet kilde er skøn. Modellen er en visuel
rekonstruktion. Den kan ikke bruges som opmåling eller fabrikationstegning.

## Kontrol og acceleration

[eiffel-check.scm](../../../eiffel-check.scm) kontrollerer alle tre niveauer
med `bounding-box` og `intersect`. RayGays kasser udvider deres søgeboks
med 0,1 procent på hver side. Derfor går den samlede søgeboks fra
(-62,525, -4,004, -62,525) til (62,525, 330,0000023, 62,525).
Stråler mod de fysiske flader måler ±62,5 m, bund -4 m og top 330 m.
Testen måler også dækkenes overflader, yderkanter og frihøjden under
buen. Fire lodrette stråler kontrollerer fri passage ved elevatorskaktene.
De er stikprøver. Der er ikke kørt en fuld kollisionsanalyse af tårnet.

`et-pack` samler en flad liste med `make-bound`. Hver gruppe får sit eget
kd-træ. `et-copy` bruger `make-instance` til rotation og placering, så
træerne for gitterflader, ti nittehoveder, paneler og hele sider kan
genbruges. CSG er reserveret til lokale udskæringer og overlap, blandt
andet i dæk, møtrikker og knudeplader. Hver instans skal flyttes som
helhed, da træets indeks er bygget i gruppens lokale koordinater.
