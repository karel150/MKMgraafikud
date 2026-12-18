# Eesti majandus numbrites

Avalik näidikulaud. Avaleht on **Ülevaade**: automaatne kokkuvõte, majandususaldus, neli põhinäitajat, SKP kasv ja Eesti koht edetabelites, kõik samadest andmefailidest. Sealt ja vahekaartidelt pääseb viide vaatesse:

1. **Majandusplaani näitajad**: majandusplaaniindeks ja selle 8 alamnäitajat (tasemed, muutused, soojuskaart, andmetabel).
2. **Eesti majanduse graafikud**: 39 näitajat (neist 19 põhinäitajat, kuni 3 iga valdkonna kohta) kuu-, kvartali- ja aastavaatega.
3. **Eesti positsioon indeksites**: 13 rahvusvahelist indeksit (MAPO to-do faili leht „2.1 Indeksid“), jaotatud põhi- ja täiendavateks.
4. **Rahvusvaheline võrdlus**: 26 näitajat Eurostati ja Euroopa Keskpanga andmetel Eesti, Läti, Leedu, Soome ja Rootsi kohta. Need on vahekaardi 2 näitajad, millel on Eurostatis võrreldav vaste (sh Statistikaameti näitajate vasted, nt ühtlustatud THI, tööjõukulu indeks).
5. **Teiste asutuste ülevaated**: lingid teiste asutuste majandusnäitajatele, prognoosidele ja analüüsidele.

Andmed uuendatakse automaatselt tööpäeviti GitHub Actionsiga. Leht on staatiline: HTML, JavaScript ja JSON-failid, ilma serverita. Graafikud on tehtud ECharts'iga (Apache 2.0).

## Kuidas see töötab

```
Statistikaamet, Eurostat ──► R/uuenda.R ──► docs/data/*.json ──► docs/index.html
andmed/indeksid*.csv     ──┘   (GitHub Actions,                  (GitHub Pages või
                                tööpäeviti 8.05)                  MKM-i server)
```

* **R** laadib andmed ja arvutab majandusplaaniindeksi (sinu metoodika, fail `R/majandusplaaniindeks_sca.R`). Majandususaldus (ESI) ja tootmisvõimsuse rakendatus tulevad otse Eurostatist (`ei_bssi_m_r2`, `ei_bsin_q_r2`, sesoonselt korrigeeritud); Statistikaameti baromeetritest hinnangut enam ei arvutata.
* **Leht** loeb JSON-failid. Kvartali- ja aastavaated, aastamuutused ja z-skoorid arvutab leht ise.
* **Eurostati päringud** tehakse kuni kolme katsega ja iga andmestik laaditakse käivituse jooksul üks kord (`get_eurostat`, `eurostat_plaan` failis `R/abi.R`).
* **Andmefail kirjutatakse ainult siis, kui andmed muutusid.** Päeval, mil midagi uut ei avaldatud, commit'i ei teki. Viimase kontrolli aeg on failis `docs/data/seis.json`, mis avaldatakse koos lehega, kuid ei lähe repo ajalukku (`.gitignore`).
* **Kokkuvõtvad lõigud kirjutab tehisaru** (vt „Tehisaru koostatud tekstid" allpool). Kui see ebaõnnestub või on välja lülitatud, koostab leht lõigud nagu varem lihtsate reeglite järgi.
* **Kaitse vigase uuenduse vastu:** kui mõne seeria laadimine ebaõnnestub või andmed tunduvad valed (tühi seeria, väärtused väljaspool lubatud vahemikku, viimane periood varasem kui eelmisel korral), jääb alles eelmine töötav versioon. Hoiatus läheb faili `hoiatused.txt` ja GitHub saadab teavituse.

## Failid

| Fail | Mis see on |
|---|---|
| `R/uuenda.R` | Peaskript. Käivitab kõik ja kirjutab `docs/data/*.json`. |
| `R/naitajad.R` | 15 majandusnäitaja päringud (Statistikaamet PXWeb, Eurostat). |
| `R/majandusplaaniindeks_sca.R` | Majandusplaaniindeksi arvutus. Sinu skript, ainus muudatus on lõpus: Exceli, RDS-i ja jooniste asemel kirjutatakse JSON. |
| `R/vordlus.R` | Rahvusvahelise võrdluse andmed Eurostatist (`docs/data/vordlus.json`). Riike saab muuta muutujas `VORDLUS_RIIGID`. |
| `R/indeksid.R` | Teeb edetabelite CSV-failidest JSON-i. |
| `R/abi.R` | Ühised abifunktsioonid: päringud, kontrollid, JSON-i kirjutamine. |
| `andmed/indeksid.csv` | Edetabelid, üks rida edetabeli kohta. Arve ja silte muuda vormiga „Uuenda indeksit" (vt allpool); pikad tekstid muuda failis. WGI ja B-READY kohad laadib robot Maailmapanga API-st. |
| `andmed/indeksid_vordlus.csv` | Võrdlusriikide kohad edetabelites. **Uuendatakse käsitsi.** |
| `docs/data/kokkuvote.json` | Analüütiku kokkuvõte avalehele ja graafikute lehele. Täidetuna näidatakse seda (lisaks `autor`, `kuupaev`); tühjalt jäetuna kirjutab lõigu tehisaru ja selle puudumisel leht ise reeglite järgi. **Muudetakse käsitsi.** |
| `andmed/maksuvola_ulevaade.csv` | Maksu- ja Tolliameti maksuvõla ülevaate koopia. Robot laadib värske faili EMTA lingilt; seda koopiat kasutatakse ainult siis, kui allalaadimine ebaõnnestub (siis tekib hoiatus). |
| `andmed/ulevaated.csv` | Teiste asutuste ülevaadete lingid (veerud `grupp`, `pealkiri`, `url`). **Uuendatakse käsitsi**, ka GitHubi veebis. Read on lehel samas järjekorras. |
| `docs/index.html` | Veebileht. |
| `docs/data/` | Andmefailid. Neid kirjutab robot, käsitsi ei muuda (v.a `kirjeldused.json`). |
| `docs/data/kirjeldused.json` | Näitajate nimed, valdkonnad, põhinäitaja märge ja selgitused (indikaatorite tabeli lehelt 2.1 AS-IS). **Muudetakse käsitsi.** |
| `docs/lib/`, `docs/fonts/` | ECharts ja fondid. Asuvad samas kohas, et leht ei laadiks midagi välistest teenustest. |
| `docs/data/aitekstid.json` | Tehisaru koostatud kokkuvõtvad lõigud (avaleht, graafikud, indeksid, rahvusvaheline võrdlus). Kirjutab robot, käsitsi ei muuda. |
| `andmed/taie.csv` | TAIE arengukava mõõdikute nimed, sihttasemed, allikad ja käsitsi hoitavad väärtused. **Muudetakse käsitsi.** |
| `docs/data/taie.json` | TAIE mõõdikute leht: aegread koos sihttasemetega. Kirjutab robot (`R/taie.R`). |
| `docs/data/uuendused.json` | Andmemuudatuste logi: mis seeria sai uue perioodi ja mille varasem väärtus parandati. Sellest tehakse graafikute lehel kast „Viimati uuenenud". Kirjutab robot (`logi_muudatused`), hoitakse 21 päeva. Kui logi on kadunud või tühi, saab selle git-ajaloost taastada: `python3 tools/uuenduste_logi_ajaloost.py`. |
| `tools/ai_kokkuvotted.mjs` | Tellib tehisarult kokkuvõtvad lõigud ja kontrollib need üle (vt allpool). |
| `tools/ai_test.mjs` | Kontrollfunktsioonide testid: `node tools/ai_test.mjs`. |
| `tools/echarts-kooste.mjs` | ECharts'i kohandatud kooste kirjeldus: `docs/lib/echarts.min.js` sisaldab ainult lehel kasutatavaid graafikutüüpe. Uue tüübi lisamisel ehita fail uuesti (juhis faili päises). |
| `.github/workflows/uuenda.yml` | Automaatne uuendamine ja avaldamine. |
| `mkm-ee/manustamine.html` | Koodijupp mkm.ee veebimeeskonnale. |


## Elektri börsihind

Näitaja 37 on Nord Pooli järgmise päeva turu hind (€/MWh), mis laaditakse Eleringi avalikust
API-st (`dashboard.elering.ee/api/nps/price`, võtit pole vaja). Eleringi andmetes on Eesti, Läti,
Leedu ja Soome hinnapiirkond; Rootsi hindu seal ei ole, seetõttu Rootsit võrdluses pole.
Rootsi lisamiseks on vaja ENTSO-E läbipaistvusplatvormi API-võtit.

* Veerandtunni- ja tunnihinnad keskmistatakse esmalt tunniks, kuu keskmine on tundide keskmine
  (Eesti aja järgi). Jooksvat kuud ei näidata; kvartal ja aasta on kuude keskmised.
* Avalehe mõõdikus on Eesti tänase päeva keskmine hind ja see, kui suur osa viimase 365 päeva
  päevahindadest on sellest madalamad (protsentiil; poolringi keskel on aasta mediaan).
  Päevahinnad on `naitajad.json` väljal `elekter_paev` (viimased 400 päeva). Kui tänast hinda
  failis pole (nt nädalavahetusel), näidatakse viimast päeva koos kuupäevaga.
* Nord Pooli enda andmeportaalist andmeid ei võeta: avalik edasilevitamine vajab tasulist litsentsi.

## Regionaalne statistika (vahekaart)

Vahekaardil „Regionaalne statistika“ on Eesti maakondade kaart (ECharts `MapChart`, kooste failis
`tools/echarts-kooste.mjs`) ja selle kõrval järjestatud tulbad. Praegu näitab see korteriomandite mediaanhinda
€/m² maakondade kaupa viimase 12 kuu kohta (`naitajad.json` väli `kinnisvara_maakonnad`).

Maakondade piirid on staatiline fail `docs/data/maakonnad.geojson` (robot seda ei kirjuta). Allikas on
Maa- ja Ruumiameti haldusjaotuse kiht `https://geoportaal.maaamet.ee/docs/haldus_asustus/maakond_shp.zip`,
lihtsustatud nii:

```bash
npx mapshaper@0.6 -i maakond.shp encoding=utf8 -filter-islands min-area=3km2 -simplify 0.4% keep-shapes \
    -proj wgs84 -filter-fields MKOOD,MNIMI -o format=geojson precision=0.001 maakonnad.geojson
```

Seejärel on omadused asendatud väljadega `kood` (MKOOD) ja `nimi` (maakonna nimi ilma sõnata „maakond“),
sest lähtefaili nimedes on täpitähed vales kodeeringus. Fail laaditakse alles vahekaardi avamisel.

## Korteriomandite tehingud (näitajad 57–59)

Maa- ja Ruumiameti tehingute andmebaasi hinnastatistika JSON-liides
`https://statistika.kataster.ee/api/tehingud/hinnad` (sama, mida kasutab leht statistika.kataster.ee/kinnisvara),
`statistikaLiik=korteriomand`, ilma kärpimiseta. Igast vastusest võetakse rida `KOKKU`: tehingute arv, koguväärtus ja
mediaanhind €/m² (`yhikuHindMed`). Kvartalid ja aastad alates 2015, kuni 12 perioodi ühes päringus
(`perioodid=AAAAKK-AAAAKK,...`; perioodina lubab liides ainult kuud, kvartalit või aastat). Piirkonnad on muutujas
`KV_PIIRKONNAD`: Eesti (`piirkondId=1`), Eesti ilma Tallinnata (2), Tallinn (ov 0784), Tartu linn (ov 0793).
Maakondade võrdlus on viimase nelja lõppenud kvartali kohta ühe vahemikuna (ilma `perioodid`-parameetrita).
Aadress pannakse kokku ise, sest liides ei tunnista komasid kujul `%2C`. Päritakse kord nädalas
(`naitajad.json` väli `kinnisvara_uuendatud`, `KINNISVARA_ALATI=1` sunnib). Andmed on informatiivsed, mitte
ametlik statistika. Avalehe ülemises reas on Eesti mediaanhind (Korter).

## Puidu ja puittoodete ekspordi kilohind (näitaja 55)

Eurostati Comext `DS-045409`, eksport (`flow=2`) kõikidesse riikidesse, näitajad `VALUE_IN_EUROS` ja
`QUANTITY_IN_100KG` (kogus on 100 kg ühikutes). Tooterühmad on muutujas `PUIT_HS`: grupp 44 kokku, 4401
(küttepuit ja graanulid), 4403 (ümarpuit), 4407 (saematerjal), 4418 (ehituspuusepatooted), puitmajad
(940610, alates 2017) ja puitmööbel (940161, 940169, 940330, 940340, 940350, 940360). Mitme koodiga rühmal
liidetakse koodid kuu kaupa. Võrdluslehel on kõik kolm (grupp 44, puitmajad, puitmööbel) ühel graafikul riigiti rühmitatud tulpadena
(kaardi väli `ryhmad`). JSON-i
kirjutatakse kuude väärtus (mln €) ja kogus (mln kg). Kilohind arvutatakse lehel perioodi väärtuste ja
koguste summast. Võrdluslehel on Eesti, Läti, Leedu, Soome ja Rootsi.

## Automatiseerimisseadmete netoimport (näitaja 54)

Eurostati Comexti andmestik `DS-045409` (API `ec.europa.eu/eurostat/api/comext/dissemination/statistics/1.0/data/`),
Eesti kaubavahetus kõigi riikidega (`partner=WORLD`), väärtus eurodes kuude kaupa, import (`flow=1`) ja
eksport (`flow=2`). Kaubakoodid on Acemoglu ja Restrepo põhiloendist (HS 2012), loend on muutujas
`AUTOMATISEERIMINE_HS` failis `R/abi.R`. Terveid rubriike katvad vahemikud (8444–8447, 8456–8466, 9032)
päritakse HS4 tasemel. 3D-printerid on HS 2022-s rubriigis 8485. Seda arvestatakse alates 2022. aastast,
sest varem tähendas sama kood muid masinaosi. Leht näitab netoimporti (import − eksport) ning eraldi
importi ja eksporti.

Kaart 54b jagab Eesti netoimpordi kategooriatesse (`AUTOMATISEERIMINE_GRUPID`, kaubakoodi järgi funktsioonis
`automatiseerimise_grupp`). Võrdluslehel on Eesti, Läti, Leedu, Soome ja Rootsi aasta netoimport
protsendina sama aasta SKP-st (kvartalite summa, `namq_10_gdp` jooksevhindades). Kõik viis riiki päritakse
Comextist ühe päringuga. EL-27 koondit ei näidata, sest selle `WORLD` hõlmab liidusisest kaubavahetust.

## Tallinna börs (näitajad 66, 66b, 67)

Nasdaq Baltic statistikalehe liidesed, võtit pole vaja (`R/abi.R`: `nasdaq_indeks`, `nasdaq_kapitalisatsioon`, `nasdaq_kap_kuud`).

* **66/66b OMX Tallinna indeks** (`borsi_indeks_m`, `borsi_indeks_a`): koguindeks OMXTGI päevaandmetest
  (`statistics/en/charts/charts_data_json?filter=1&indexes[]=OMXTGI&start=…&end=…`; ilma `filter=1`
  antakse vaikimisi indeks). Kuu ja aasta viimase kauplemispäeva sulgemisväärtus, jooksev periood
  viimase päeva seisuga; viimane päev on väljal `borsi_viimane`. Muutuse arvutab leht.
* **67 turukapitalisatsioon** (`borsi_kap_m`, mld €): `statistics/en/capitalization?download=1&start=K&end=K`
  annab XLSX-i väärtpaberite kaupa; lehelt `TLN` liidetakse aktsiad (reguleeritud turg + First North),
  võlakirjad välja. Üks päring kuu lõpu kohta: lõppenud kuud võetakse eelmisest failist, eelmine ja
  jooksev kuu päritakse alati uuesti, puuduvad kuud täidetakse 3-minutilise eelarve piires
  (`NASDAQ_KAP_EELARVE_S`), nii et ajalugu täitub esimestel päevadel järk-järgult.
* Kvartali ja aasta vaade on perioodi viimane väärtus (`perLopp` lehel).

## Lennu- ja laevareisijad (näitajad 64, 65)

* **64 lennureisijad** (`lennureisijad_m`, tuhat kuus): Eurostat `avia_paoc`, `geo=EE`, `tra_meas=PAS_CRD`
  (veetud reisijad, saabunud + lahkunud), `tra_cov=TOTAL`, `schedule=TOTAL` – kõik Eesti lennujaamad.
  Statistikaameti `TS205` on paar kuud värskem, aga ainult Tallinna lennujaama kohta, alates 2024 ja
  teise mõõdikuga (sõitjad pardal), seega ridu ei liideta.
* **65 laevareisijad** (`laevareisijad_q`, tuhat kvartalis): Eurostat `mar_pa_qm`, `rep_mar=EE`,
  `direct=TOTAL`, `tra_cov=TOTAL` – Eesti sadamates peale ja maha läinud reisijad, ristluse reisijateta.
  Statistikaametil laevareisijate kuu- ega kvartalitabelit pole; Eurostati viide on umbes kaks kvartalit.
* Lehel on kvartal ja aasta kuude/kvartalite summa (ainult täis perioodid).

## Erasektori teadus- ja arendustegevus (näitajad 60–63)

Erasektor = ettevõtlussektor (BES) + kasumitaotluseta erasektor (PNP); sektorite väärtused
liidetakse ja aasta jääb alles ainult siis, kui mõlemal on väärtus. Kõik Statistikaametist, alates 2007.

* **60, töötajad**: `TD01`, kõik T&A töötajad (`Ametikoha liik = _T`), täistööaja ekvivalent
  (`ta_era_tae_a`) ja isikute arv (`ta_era_isikud_a`).
* **61, kulutused**: sisesed kulutused `TD050` (`ta_era_sise_a`, mln €). Välised kulutused
  (`ta_era_valis_a`) avaldatakse ainult ettevõtlussektori kohta: `TD024` (EMTAK 2008) ja alates 2025
  `TD0240` (EMTAK 2025). 2026. aasta lõpu seisuga on need olemas kuni 2021. aastani, hilisemad on tühjad (`..`).
* **62, muutus**: leht arvutab eelmise kolme seeria aastamuutuse.
* **63, osatähtsus SKP-s**: sisesed kulutused / `TD052` SKP jooksevhindades (sama SKP, mida
  Statistikaamet kasutab T&A osatähtsuse jaoks), `ta_era_skp_a`.

## Sooline palgalõhe (näitaja 68)

Eurostati korrigeerimata sooline palgalõhe (`sdg_05_20`, `unit = PC`, `nace_r2 = B-S_X_O`): meeste ja
naiste keskmise brutotunnitasu vahe protsendina meeste keskmisest, vähemalt 10 töötajaga ettevõtted,
tegevusalad B–S v.a O. Eesti ja EL-27 seeriad on `palgalohe_a_ee` ja `palgalohe_a_eu` (`naitajad.json`),
riikide võrdlus `palgalohe_a_<riik>` (`vordlus.json`). Kui `sdg_05_20` ei vasta, võetakse sama rida
tegevusalati tabelist `earn_gr_gpgr2`. Ainult aastaandmed, Eurostat avaldab need umbes poolteise-aastase viitega.

## Tööjõu tootlikkus tegevusalati EL-27 suhtes (näitajad 56, 56b)

Lisandväärtus (`nama_10_a10`, `B1G`) jagatud hõivatute arvuga siseriikliku mõiste järgi
(`nama_10_a10_e`, `EMP_DC`, `THS_PER`) samal tegevusalal, Eesti protsendina EL-27 tasemest. Kaks mõõtu:
jooksevhindades eurodes (`CP_MEUR`, nominaalne) ja ostujõu standardis (`CP_MPPS_EU27_2020`). Tegevusalad on
muutujas `SEKTORID_EL`: kokku, A, C, F, G–I, J, K, M–N. Kaart 56 näitab viimast aastat tegevusalade kaupa,
kaart 56b PPS-taset ajas.

## Tootlikkus: TFP ja tegevusalad

* **Näitaja 52, kogutootlikkus (TFP)**: Euroopa Komisjoni AMECO muutuja `ZVGDF` (kogu majandus,
  2020 = 100). Laaditakse komisjoni ametlikust levitusliidesest (Redisstat,
  `webgate.ec.europa.eu/ecfin/redisstat/api/dissemination/statistics/1.0/data/AMECO_CHAPTER08-02`,
  JSON-stat, võtit pole vaja). Andmestik on AMECO peatükk 8.2 ja muutuja kood on dimensioonis `ITEM`;
  muutuja ja andmestiku vastavus on `R/abi.R` muutujas `AMECO_ANDMESTIKUD`. Vana AMECO liides
  suletakse 2026. aasta novembris, DBnomicsi koopia oli aeglane. Komisjoni prognoosiaastaid ei võeta: alles jäävad aastad enne jooksvat aastat.
  Graafikute lehel on Eesti ja EL-27, võrdluslehel ka naaberriigid.
  AMECO uueneb kaks korda aastas, seega päritakse TFP-d kord nädalas:
  kolmapäeviti või siis, kui viimasest katsest (`naitajad.json` väli `tfp_uuendatud`, ka ebaõnnestunud
  katse) on möödas vähemalt 7 päeva. Nii tuleb tõrke korral hoiatus kõige rohkem kord nädalas. `AMECO_ALATI=1` sunnib uuendama.
* **Näitaja 53, tootlikkus tegevusalati**: lisandväärtus töötatud tunni kohta, 2015 = 100.
  Mahu muutus tuleb Eurostati andmestikust `nama_10_a10` (B1G, `CLV_PCH_PRE`) ja tunnid andmestikust
  `nama_10_a10_e` (EMP_DC, `THS_HW`). Aheldatud mahu aastamuutus ei sõltu Eurostati baasaastast.
  Tegevusalad: kokku, B–E, F, G–I, J, M–N.

## Sadamad (IMF PortWatch)

Näitajad 38 (sadamate hinnanguline eksport ja import, tuhat tonni) ja 39 (laevakülastused) tulevad
IMF PortWatchi avalikust ArcGIS-teenusest `Daily_Ports_Data` (võtit pole vaja). Viide:
„UN Global Platform; IMF PortWatch (portwatch.imf.org)“.

* Andmed on laevade satelliitpositsioonidel (AIS) põhinevad **hinnangud**, esialgsed ja muutuvad.
  Need hõlmavad ainult kaubalaevu (mitte reisiparvlaevu), seega on tase ametlikust
  sadamastatistikast tunduvalt madalam – kasulik on eelkõige muutus ja suund.
* Päringud tehakse serveris koondatuna (`outStatistics`), päevade kaupa riigi ja aasta kohta;
  kui aasta korraga ei õnnestu (nt Rootsi), küsitakse kuu kaupa. Ühe riigi rike ei mõjuta teisi.
* Kuu loetakse täielikuks, kui andmed katavad selle viimase päeva. PortWatch uueneb kord nädalas
  ja maha jääb umbes nädal.
* Võrdluses (Eesti, Läti, Leedu, Soome, Rootsi) on muutus aasta varasemaga, sest sadamate suurus
  on väga erinev.
* `naitajad.json` väli `sadamad_kiire`: viimase 28 päeva hinnanguline eksport võrreldes sama 28
  päevaga 364 päeva varem (samad nädalapäevad). Lehel seda praegu ei näidata: avalehe ribal on
  selle asemel elektri börsihinna kuu keskmine (`elekter_m`), nool näitab muutust aasta varasemaga.

**Uuendussagedus.** PortWatch avaldab andmed kord nädalas (teisipäeval, hoolduse ajal on teenus
maas), seega päritakse seda ainult kolmapäeviti või siis, kui viimasest õnnestunud uuendusest
(`naitajad.json` väli `sadamad_uuendatud`) on möödas vähemalt 7 päeva. Uuesti päritakse ainult
eelmine ja jooksev aasta, varasemad kuud võetakse eelmisest failist. PortWatchi päringutel on oma
ajaeelarve (`PORTWATCH_AJAEELARVE_MIN`, vaikimisi 6 min), et hätta jäänud ArcGIS ei sööks ära
kogu uuenduse aega. `PORTWATCH_ALATI=1` sunnib uuendama.

## TAIE mõõdikud

Vahekaart „TAIE mõõdikud" näitab teadus- ja arendustegevuse, innovatsiooni ning ettevõtluse arengukava 2021–2035 seirenäitajaid (arengukava lisa 3) nelja eesmärgi kaupa. Graafiku katkendjoon on 2035. aasta sihttase.

Kuue mõõdiku aegrea laeb `R/taie.R` ise: riigieelarveline TA rahastus ja tööjõu tootlikkus Eurostatist, erasektori TA kulutused ja eksport majandusnäitajate failist, mittemateriaalne põhivara ja teadlaste arv Statistikaametist. Euroopa innovatsiooni tulemustabeli koht võetakse indeksite failist, nii et see uueneb koos indeksite lehega.

Ülejäänud neljal mõõdikul masinloetavat allikat ei ole (lepingulise TA maht tuleb baasfinantseerimise alusandmetest, enamtsiteeritud artiklite osakaal innovatsiooni tulemustabelist, Harjumaa-väline SKP nõuab piirkondlike andmete kokkupanekut ja Doing Business'i lõpetas Maailmapank 2021. aastal). Nende viimane teada olev tase on failis `andmed/taie.csv` veergudes `aasta` ja `vaartus`; leht näitab neid ilma graafikuta koos selgitusega.

Uue mõõdiku või uue käsitsi väärtuse lisamiseks muuda `andmed/taie.csv`-d; aegrea lisamiseks tuleb `R/taie.R`-i kirjutada ka päring.

## Majandusprognoosid

Vahekaart „Prognoosid“ võrdleb Rahandusministeeriumi, Eesti Panga, Euroopa Komisjoni, IMF-i,
Swedbanki, SEB ja LHV viimaseid prognoose majanduskasvu, inflatsiooni ja töötuse määra kohta.
Andmed koostab `R/prognoosid.R` failiks `docs/data/prognoosid.json`.

* Kõigi asutuste, ka IMF-i arvud on failis `andmed/prognoosid.csv`, mida uuendatakse vormiga
  (vt allpool). Kui asutus mõnda arvu ei avalda, jääb see lehel tühjaks, mitte hinnatuks.
* IMF-i DataMapperi API keelab GitHub Actionsi päringud (HTTP 403), seetõttu IMF-i automaatselt
  ei laadita. IMF avaldab World Economic Outlooki aprillis ja oktoobris (vahepealsed uuendused
  jaanuaris ja juulis); arvud on DataMapperis (`imf.org/external/datamapper`, Eesti profiil).

### Prognoosi uuendamine vormiga

1. Ava repo **Issues → New issue → Uuenda prognoosi**.
2. Vali asutus, sisesta avaldamise kuupäev (nt `22.09.2026`), link ja arvud – iga aasta eraldi
   reale kujul `2026: 2,5`.
3. **Uus kuupäev = uus prognoos:** asutuse senised arvud asendatakse ja tühjaks jäetud näitajat
   asutus ei avaldanud. **Sama kuupäev = parandus:** muudetakse ainult sisestatud aastaid;
   `2027: -` kustutab ühe aasta, lahtris ainult `-` terve näitaja.
4. Vajuta **Create**. Robot kirjutab muudatuse tabelisse, käivitab lehe uuenduse ja vastab
   kokkuvõttega (mis muutus millest milleks). Vea korral ütleb, mis on valesti; paranda
   sissekanne (Edit) ja robot proovib uuesti.

Vormi saavad kasutada ainult repo omanik ja liikmed. Vormi sisu töötleb `tools/prognoosi_vorm.py`,
tööd juhib `.github/workflows/prognoosi-vorm.yml`. Uue asutuse lisamiseks lisa see skripti
nimekirja `ASUTUSED` ja vormi rippmenüüsse.
* Näidatakse jooksva ja kahe järgmise aasta prognoose; „Keskmine“ arvutatakse, kui arv on
  vähemalt kolmelt asutuselt.

## Tehisaru koostatud tekstid

Avalehe, graafikute, indeksite ja rahvusvahelise võrdluse kokkuvõtvad lõigud kirjutab iga uuenduse järel tehisaru (Anthropicu API). Lehel on nende juures silt „Tehisaru kokkuvõte" ja selgitus, et teksti koostas tehisaru.

Mida skript `tools/ai_kokkuvotted.mjs` teeb:

1. Avab lehe peata brauseris (sama kood, mida näeb lugeja) ja võtab sealt **reeglipõhise mustandi** ning viimaste perioodide arvud. Nii on tekstis täpselt need arvud, mis on graafikutel – mudel ise arve ei arvuta ega otsi mujalt.
2. Küsib iga lõigu kohta ühe vastuse. Kui lähteandmed pole eelmisest korrast muutunud, vana tekst jääb ja päringut ei tehta.
3. **Kontrollib vastuse üle:** iga arv peab esinema lähtematerjalis, lauseid peab olema kokkulepitud arv, prognoose ja soovitusi ei tohi olla. Esimese ebaõnnestumise järel küsitakse uuesti; kui ka see ei kõlba, jääb kehtima eelmine tekst.
4. Kirjutab tulemuse faili `docs/data/aitekstid.json` ainult siis, kui tekst muutus.

Kui midagi ebaõnnestub (API, brauser, kontroll), läheb hoiatus faili `hoiatused.txt` ja GitHub saadab teate; leht näitab eelmist teksti või reeglipõhist kokkuvõtet. Analüütiku käsitsi kirjutatud tekst failis `docs/data/kokkuvote.json` on alati tähtsam kui tehisaru oma.

Seadistamine GitHubis (*Settings → Secrets and variables → Actions*):

| Nimi | Kus | Mille jaoks |
|---|---|---|
| `ANTHROPIC_API_KEY` | Secrets | API võti. Ilma selleta tekste ei uuendata (tuleb hoiatus). |
| `AI_MUDEL` | Variables (valikuline) | Mudeli nimi, vaikimisi `claude-sonnet-5-5`. |
| `AI_TEKSTID` | Variables (valikuline) | Väärtus `0` lülitab tehisaru tekstid välja ja leht läheb tagasi reeglipõhistele. |

Maht on väike (viis päringut päevas, ainult andmete muutumisel), seega kulu on sendid kuus.

Oma arvutis proovimiseks (nõuab Chrome'i ja Node.js-i):

```bash
npm install --no-save puppeteer-core@25
ANTHROPIC_API_KEY=... node tools/ai_kokkuvotted.mjs .
```

## Indeksite uuendamine vormiga

Edetabeli uue väljaande andmeid ei pea CSV-faili käsitsi kirjutama.

1. Ava repos **Issues → New issue → Uuenda indeksit**.
2. Vali indeks ja täida lahtrid, mida tahad muuta. Tühjaks jäetud lahtrit ei muudeta; lahtri sisu kustutamiseks kirjuta `-`.
3. Uue väljaande puhul märgi linnuke „See on uus väljaanne": senine aasta, koht ja skoor tõstetakse ise eelmise väljaande alla.
4. Vajuta **Create**. Robot kirjutab muudatuse tabelisse, käivitab lehe uuenduse ja vastab sissekandele kokkuvõttega (mis väli muutus millest milleks). Kui vormis on viga, ütleb vastus, mis on valesti; paranda sissekanne (Edit) ja robot proovib uuesti.

Vormi saavad kasutada ainult repo omanik ja liikmed. Vormis ei ole pikki tekste (kirjeldus, piirangud, „mida see näitab") ega WGI-d ja B-READY-d.

Uue indeksi lisamisel lisa rida faili `andmed/indeksid.csv` ja sama lühend vormi rippmenüüsse (`.github/ISSUE_TEMPLATE/indeksi-uuendus.yml`). Vormi sisu töötleb `tools/indeksi_vorm.py`, tööd juhib `.github/workflows/indeksi-vorm.yml`.

## Esmakordne seadistamine

### 1. Proovi oma arvutis

Vaja on R-i (4.3 või uuem) ja RStudio't.

```r
# RStudios: File > Open Project... või ava kaust ja sea see töökaustaks
install.packages(c("tidyverse", "eurostat", "httr", "jsonlite"))
source("R/uuenda.R")      # ~2–5 minutit
```

Kontrolli konsoolist, et lõpus oleks kirjas „Valmis, hoiatusi pole“. Kui on hoiatusi, loe `hoiatused.txt`.

Lehe vaatamiseks käivita kohalik veebiserver. Lihtsalt `index.html`-i topeltklõpsuga avamine ei tööta, sest brauser ei luba failist JSON-it laadida.

```r
# variant A (R):
install.packages("servr"); servr::httd("docs")
```
```bash
# variant B (Python):
python -m http.server 8000 --directory docs     # ava http://localhost:8000
```

### 2. Repo GitHubis

Repo asub MKM-i GitHubi organisatsioonis: **https://github.com/mkm-ee/MKMgraafikud**. Leht on aadressil **https://mkm-ee.github.io/MKMgraafikud/**.

Repo tõsteti 18.12.2026 isiklikult kontolt `karel150` organisatsiooni (**Settings → General → Transfer ownership**). Vana repo aadress `github.com/karel150/MKMgraafikud` suunab GitHubis ise uude kohta. Vana lehe aadress `karel150.github.io/MKMgraafikud/` suunab brauseris edasi tänu eraldi repole [`karel150/karel150.github.io`](https://github.com/karel150/karel150.github.io). Seda repot ei tohi kustutada. Andmefailide otselugemiseks (nt telefoni vidin) kasuta uut aadressi, sest vana aadress annab programmidele vastuseks vea 404.

Kui repo on vaja kunagi uuesti seadistada (nt teise organisatsiooni või koopiana):

1. **Settings → Pages → Build and deployment → Source: GitHub Actions.**
2. **Settings → Secrets and variables → Actions:** lisa saladus `ANTHROPIC_API_KEY` (tehisaru kokkuvõtete jaoks). Repo üleandmisel tuleb see kaasa.
3. Töövood küsivad vajalikud õigused ise (`permissions:` töövoo failides), seega organisatsiooni vaikimisi õigus „Read“ neid ei sega.
4. **Actions → Uuenda andmed ja avalda → Run workflow.** Esimene käivitus paigaldab R-i paketid, see võtab umbes 5–10 minutit. Järgmised käivitused on vahemälu tõttu kiiremad.

### 3. Turvalisus ja vastutus

* Lülita organisatsioonis sisse kahefaktoriline autentimine.
* **Settings → Rules → Rulesets → New branch ruleset** harule `main`: lülita sisse *Restrict deletions* ja *Block force pushes*. Nõuet „Require a pull request“ ära lisa: uuendustöö ja vormid salvestavad andmed otse `main` harusse ja jääksid muidu seisma. Muudatused koodis tee siiski eraldi haru ja pull requesti kaudu.
* Anna töökaaslastele õigus meeskonna kaudu: loo organisatsioonis meeskond (*team*), lisa sinna inimesed ja anna meeskonnale repos (**Settings → Collaborators and teams**) roll **Write**.
* **Settings → Notifications** (isiklik) või **Watch → Custom → Actions**: lisa teavitustesse vähemalt kaks inimest, et ebaõnnestunud uuendused ei jääks märkamata.

### 4. Oma domeen (valikuline)

Kui IT lubab alamdomeeni (näiteks `naitajad.mkm.ee`):

1. DNS-is: `CNAME naitajad.mkm.ee → mkm-ee.github.io`
2. **Settings → Pages → Custom domain:** `naitajad.mkm.ee`, seejärel lülita sisse **Enforce HTTPS**.

### 5. Lisamine mkm.ee lehele

Anna veebimeeskonnale fail `mkm-ee/manustamine.html`. Selles on:

* iframe koos kohustusliku `title` atribuudiga,
* väike skript, mis muudab iframe'i kõrgust vastavalt sisule (leht saadab oma kõrguse `postMessage`-iga; vastu võetakse ainult õigelt aadressilt),
* link eraldi lehele, kui iframe'i ei saa kasutada.

## Igapäevane töö

**Midagi ei ole vaja teha.** Robot käivitub tööpäeviti kell 8.05 Eesti aja järgi, nii suvel kui talvel. Uued andmed salvestatakse ja leht avaldatakse automaatselt.

Kui GitHub saadab teavituse „Run failed“:

1. Ava **Actions** ja vaata töö *uuenda* logi. Hoiatused on kollaselt märgitud.
2. Leht töötab edasi viimaste korrektsete andmetega. Pakilist ohtu pole.
3. Tavalised põhjused:
   * **API oli ajutiselt maas.** Järgmine käivitus parandab ise. Soovi korral vajuta **Run workflow**.
   * **Statistikaamet muutis tabelit** (uus tabeli kood, baasaasta, näitaja kood). Paranda vastav päring failis `R/naitajad.R`.
   * **Eurostati andmestik muutus.** Kontrolli filtreid failis `R/naitajad.R` või `R/majandusplaaniindeks_sca.R`.

## Edetabelite uuendamine (käsitsi, paar korda aastas)

Kui ilmub uus väljaanne, muuda faile `andmed/indeksid.csv` ja `andmed/indeksid_vordlus.csv`. Seda saab teha ka otse GitHubi veebis, pliiatsiikooniga. Pärast salvestamist (commit) käivitub uuendus ise.

| Edetabel | Ilmub tavaliselt |
|---|---|
| Korruptsioonitajumise indeks (CPI) | veebruar |
| Majandusvabaduse indeks | veebruar–märts |
| IMD konkurentsivõime | juuni |
| Euroopa innovatsiooni tulemustabel (EIS) | juuni–juuli |
| Ülemaailmne innovatsiooniindeks (GII) | september |
| Maksukonkurentsivõime indeks | oktoober |
| Euroopa iduettevõtete tulemustabel (ESSS) | mai |
| IKT arengu indeks (ITU IDI) | juuni |
| IMD talentide edetabel | september |
| Ülemaailmsed valitsemise indikaatorid (WGI) | september |
| Maailmapanga B-READY | sügis |
| IMD digitaalse konkurentsivõime edetabel | november |
| Talentide konkurentsivõime indeks (GTCI) | november |

`indeksid.csv` veerud on kirjeldatud failis `R/indeksid.R`. Olulisemad: `koht` ja `riike` = Eesti koht ja riikide arv (tühi, kui edetabelit pole); `skoor`/`skaala`, kui indeks avaldab ainult skoori; `ruhm` ja `ruhmad` (eraldaja `|`), kui indeks jagab riigid tulemusrühmadesse; `silt` = lühike lisainfo kaardil; `prioriteet` 1 või 2; `pikk`, `piirang`, `koosseis` = tekstid kaardi lisainfos. `indeksid_vordlus.csv`: võrdlusriikide `koht` või `skoor`.

## Näitajate muutmine

* **Nime, selgituse või põhinäitaja märke muutmine:** muuda faili `docs/data/kirjeldused.json` (võti on näitaja number tabelis).

* **Uue näitaja lisamine:** lisa päring faili `R/naitajad.R` (`lisa("nimi", function() ..., vahemik)`). Seejärel lisa kaart failis `docs/index.html` funktsioonis `koostaGrupid` (kopeeri olemasolev kaart eeskujuks).
* **Majandusplaaniindeksi metoodika muutmine:** muuda faili `R/majandusplaaniindeks_sca.R` samamoodi nagu varem. JSON-i kirjutab funktsioon `kirjuta_majandusplaan()` faili lõpus. Kui lisad indeksisse näitaja, tuleb see lehele automaatselt.

## Enne avalikustamist

- [ ] Kõik numbrid on võrreldud allikatega.
- [ ] Arvutatud aastaväärtused, mis pole ametlikud (mediaanpalga aastakeskmine, tarbijahindade kvartalivaade), on üle vaadatud: kas need jäävad lehele või asendatakse Statistikaameti tabelitega.
- [ ] Ligipääsetavuse test (WCAG 2.1 AA): axe või WAVE, klaviatuuriga läbimine, ekraanilugeja.
- [ ] Mobiilivaade on kontrollitud.
- [ ] Kommunikatsiooniosakond on tekstid kinnitanud.
- [ ] Veebimeeskond on iframe'i ja domeeni seadistanud.
- [ ] Teavitused lähevad vähemalt kahele inimesele.

## Külastusstatistika

Lehe külastusi loeb GoatCounter (konto `mkm-toolaud`, statistika aadressil
`https://mkm-toolaud.goatcounter.com`, näeb ainult konto omanik). Skript on `docs/index.html` päises.
See ei kasuta küpsiseid ega salvesta IP-aadresse. Iga vahekaardi avamine loetakse eraldi vaatamiseks
(tee `/majandus`, `/vordlus` jne, funktsioon `loendaVaade`). Loetakse ka siis, kui leht on mkm.ee-s
iframe'is (`allow_frame`). Kohalikku testimist (localhost) ei loeta. Kui skript on blokeeritud, töötab
leht tavapäraselt edasi.
