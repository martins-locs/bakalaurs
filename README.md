
# Materiāli "BIRDNET KLASIFIKATORA PRECIZITĀTES NOVĒRTĒJUMS NIEDRĀJU PUTNU PASĪVĀ AKUSTISKAJĀ MONITORINGĀ" reproducēšanai

## Labojums (2026. gada decembris)

Skriptā `5_kludu_matrica.R` bija kļūda: BirdNet detekcijas tika atlasītas tikai pēc faila nosaukuma (laika zīmoga, kas atkārtojas starp ierīcēm), tāpēc kā viltus pozitīvas tika ieskaitītas arī detekcijas no ierakstiem, kas nav manuāli klausīti. Skripts ir izlabots (atlase pēc `audio_file` un `site_id`), un mapē `rezultati/` ir pārrēķināti faili `metrika_pa_sugam.csv`, `TP_FP_FN_rezultati.csv`, `TP_FP_FN_salidzinajums.csv`, `metriku_statistika.csv` un `violin_plot_metriku.png`. Precizitātes un F1 rādītāji bakalaura darba tekstā ir aprēķināti ar kļūdaino skriptu; labotās vērtības ir šajā tabulā.

| Rādītājs (pārklāšanās 0 s) | Sākotnēji (ar kļūdu) | Labots |
|---|---|---|
| Vidējā precizitāte starp sugām* | 12,5 % | 47,4 % |
| Vidējā jutība starp sugām* | 57,1 % | 58,3 % |
| Vidējais F1 starp sugām* | 17,8 % | 43,8 % |
| Kopējā precizitāte, 69 manuāli konstatētās sugas | 9,8 % | 48,8 % |
| Kopējā precizitāte, visas BirdNet noteiktās sugas | nav rēķināta | 41,8 % |
| Kopējā jutība | 48,7 % | 48,9 % |

\* Šie rādītāji ir minēti bakalaura darba tekstā. Kopējie rādītāji darba tekstā nav minēti; sākotnējās vērtības ir no faila `TP_FP_FN_salidzinajums.csv`, kurā bija iekļautas tikai 69 manuāli konstatētās sugas.

Ar BirdNet confidence slieksni ≥ 0,5 kopējā precizitāte (visas sugas) ir 82,0 %, ar slieksni ≥ 0,7 tā ir 88,8 %.

Pārrēķina pieņēmumi un ierobežojumi:

- Par manuāli klausītiem uzskatīti 818 Q1 ieraksti ([/rezultati/klausitie_ieraksti.csv](./rezultati/klausitie_ieraksti.csv)), nevis 878. Q1_M4 ieraksti no 2025. gada 24. maija (60 ieraksti) ir anotēti tikai daļēji: atzīmes ir 15 ierakstos, bet 18 no pārējiem 45 ierakstiem BirdNet ar confidence ≥ 0,7 nosaka sugas, kurām precizitāte citur ir augsta (pārējos Q1 ierakstos bez atzīmēm tā ir 1 no 464). Tāpēc šis bloks izslēgts pilnībā. Ja 15 anotētos ierakstus iekļauj, kopējā precizitāte ir 42,3 %. Ja par klausītiem uzskata visus 60, tā ir 36,8 %.
- 20 manuālajām atzīmēm bija kļūdaini ievadīts `site_id`. Tās piesaistītas ierakstam, kas ar šādu faila nosaukumu ir Q1 izlasē.
- Sugu līmeņa vidējie rādītāji aprēķināti 69 manuāli konstatētajām sugām (darbā minētas 70, jo viena suga manuālajā sarakstā bija pierakstīta divējādi). Kopējā precizitātē iekļautas arī sugas, ko noteica tikai BirdNet (138 sugas, 774 detekcijas pie pārklāšanās 0 s).
- Fails `manuali_klausits/manual.xlsx` ir aizstāts ar galīgo versiju (4574 atzīmes). Darba tekstā minēta 4431 atzīme. 143 atzīmes 15 Q1_M4 ierakstos pievienotas vēlāk un atrodas izslēgtajā blokā, tāpēc analīzē izmantota 4431 atzīme. Visi pārrēķinātie faili mapē `rezultati/` iegūti, palaižot `5_kludu_matrica.R` ar šo failu.
- GLMM rezultāti mapē `GLMM/` joprojām balstīti uz kļūdainajiem datiem un nav derīgi. Sliekšņi ir noteikti no jauna ar citu metodi (skat. nākamo sadaļu).

### Sugu sliekšņi BirdNET confidence skalā

Mapes `GLMM/` sliekšņus un bakalaura darba 5. pielikumu nevajadzētu izmantot divu iemeslu dēļ:

1. **Dati.** 13 modelēto sugu datos 51 % viltus pozitīvo detekciju bija no vietām ārpus Q1, bet patiesi pozitīvo detekciju ārpus Q1 nebija. Modelis tāpēc varēja atšķirt vietas, nevis pareizas un kļūdainas detekcijas.
2. **Skala.** `6_GLMM.R` slieksni nosaka GLMM prognozētajai varbūtībai, nevis BirdNET confidence vērtībai. Darbā šie skaitļi (0,0003–0,3186) kļūdaini nosaukti par ticamības (confidence) sliekšņiem, un ar tiem nevar filtrēt BirdNET detekcijas.

Skripts `7_sliekshni_confidence.R` sliekšņus nosaka tieši BirdNET confidence skalā, izmantojot labotos datus, Youden indeksu un krustenisko validāciju (5 daļas, 200 atkārtojumi, viens ieraksts vienmēr ir tikai vienā daļā). Iekļautas 10 sugas, kas pēc labojuma atbilst darba atlases kritērijiem. Laucim, lielajai zīlītei un mizložņai palikušas tikai 8 viltus pozitīvas detekcijas (vajag vismaz 10).

| Suga | Slieksnis (95 % intervāls) | Precizitāte bez → ar slieksni | Jutība bez → ar slieksni | F1 bez → ar slieksni |
|---|---|---|---|---|
| Niedru stērste | 0,30 (0,21–0,33) | 93 → 98 % | 59 → 40 % | 0,73 → 0,56 |
| Mazais svilpis | 0,30 (0,15–0,38) | 59 → 97 % | 77 → 68 % | 0,67 → 0,80 |
| Zilzīlīte | 0,27 (0,15–0,35) | 80 → 94 % | 41 → 29 % | 0,54 → 0,44 |
| Seivi ķauķis | 0,21 (0,14–0,34) | 64 → 92 % | 48 → 27 % | 0,55 → 0,42 |
| Niedru strazds | 0,19 (0,15–0,33) | 78 → 91 % | 35 → 21 % | 0,48 → 0,35 |
| Ezeru ķauķis | 0,31 (0,15–0,39) | 81 → 90 % | 66 → 36 % | 0,73 → 0,52 |
| Melnais meža strazds | 0,17 (0,14–0,24) | 77 → 89 % | 23 → 15 % | 0,36 → 0,26 |
| Ceru ķauķis | 0,31 (0,15–0,57) | 76 → 89 % | 73 → 51 % | 0,75 → 0,65 |
| Meža pīle | 0,28 (0,14–0,36) | 73 → 88 % | 75 → 49 % | 0,74 → 0,63 |
| Čuņčiņš | 0,23 (0,11–0,85) | 78 → 82 % | 51 → 32 % | 0,62 → 0,46 |

"Bez sliekšņa" ir visas detekcijas ar confidence ≥ 0,1. Jutība ir manuālo atzīmju daļa, ko BirdNET atrod, tāpēc F1 šeit ietver arī BirdNET nepamanītās balsis. Bakalaura darba GLMM daļā tās nebija iekļautas, un F1 vērtības nav tieši salīdzināmas.

Ietekme uz bakalaura darba secinājumiem:

- **4. secinājums** (F1 > 0,98 Seivi ķauķim un niedru stērstei) ar labotajiem datiem neapstiprinās. Augstākais F1 ar slieksni ir 0,80 (mazais svilpis).
- **5. secinājums** (universāls slieksnis nav pamatots) šajos datos neapstiprinās. Viens kopīgs slieksnis 0,23 dod vidējo precizitāti 91,7 %, sugu sliekšņi 90,7 %.
- **6. secinājums** (meta modeļa informācija uzlabo klasifikāciju 69,2 % gadījumu) neapstiprinās. AIC uzlabojas par vairāk nekā 2 divām sugām no 10 (ezeru ķauķim un niedru strazdam). Meta modelis tomēr noder citādi: kā filtrs pirms analīzes, kas izņem sugas, kuras šajā vietā nav gaidāmas.

Precizitāte visām BirdNET noteiktajām sugām kopā (pārklāšanās 0 s), ja patur tikai detekcijas ar meta modeļa varbūtību ≥ 0,03:

| Filtrs | confidence ≥ 0,1 | ≥ 0,23 | ≥ 0,5 | ≥ 0,7 | Izņemtas sugas | Zaudētas patiesi pozitīvas detekcijas |
|---|---|---|---|---|---|---|
| Bez filtra | 41,8 % | 63,1 % | 82,0 % | 88,8 % | – | – |
| Vieta | 45,1 % | 68,2 % | 87,0 % | 91,8 % | 20 | 1 no 2262 |
| Vieta un nedēļa | 47,3 % | 70,5 % | 89,0 % | 93,5 % | 32 | 3 no 2262 |

Robeža 0,03 nav pielāgota šiem datiem. Filtrs neizņem sugas, kas šajā vietā ir iespējamas, bet ko BirdNET ziņo kļūdaini (piemēram, mazo dzeni un ormanīti).

Ierobežojumi: izmantoti tikai Q1 ieraksti. Dažām sugām patiesi pozitīvās detekcijas nāk no ļoti maz ierakstiem (Seivi ķauķim no 6, mazajam svilpim no 9), tāpēc sliekšņi ir provizoriski. Čuņčiņam confidence gandrīz neatšķir pareizas detekcijas no kļūdainām (AUC 0,57), un tā slieksnis nav uzticams.

## Correction (December 2026)

`5_kludu_matrica.R` contained an error: BirdNET detections were filtered by file name only (a timestamp shared between devices), so detections from recordings that were never manually annotated were counted as false positives. The script is fixed (filtering by `audio_file` and `site_id`), and `metrika_pa_sugam.csv`, `TP_FP_FN_rezultati.csv`, `TP_FP_FN_salidzinajums.csv`, `metriku_statistika.csv` and `violin_plot_metriku.png` in `rezultati/` have been recalculated. The precision and F1 values in the thesis text were computed with the faulty script; the corrected values are in this table.

| Metric (overlap 0 s) | Originally (with the error) | Corrected |
|---|---|---|
| Mean precision across species* | 12.5 % | 47.4 % |
| Mean sensitivity across species* | 57.1 % | 58.3 % |
| Mean F1 across species* | 17.8 % | 43.8 % |
| Pooled precision, 69 manually confirmed species | 9.8 % | 48.8 % |
| Pooled precision, all species reported by BirdNET | not calculated | 41.8 % |
| Pooled sensitivity | 48.7 % | 48.9 % |

\* These values are stated in the thesis text. The pooled values are not stated in the thesis; the original ones come from `TP_FP_FN_salidzinajums.csv`, which covered only the 69 manually confirmed species.

With a BirdNET confidence threshold of ≥ 0.5 the pooled precision (all species) is 82.0 %, and with ≥ 0.7 it is 88.8 %.

Assumptions and limitations of the recalculation:

- 818 Q1 recordings are treated as manually annotated ([/rezultati/klausitie_ieraksti.csv](./rezultati/klausitie_ieraksti.csv)), not 878. The Q1_M4 recordings from 24 May 2025 onwards (60 recordings) are only partly annotated: 15 have annotations, while in 18 of the other 45 BirdNET reports, with confidence ≥ 0.7, species whose precision is high elsewhere (among the other Q1 recordings without annotations this happens in 1 of 464). This block is therefore excluded as a whole. If the 15 annotated recordings are included, the pooled precision is 42.3 %. If all 60 are counted as annotated, it is 36.8 %.
- 20 manual annotations had a mistyped `site_id`. They were assigned to the recording with the same file name that is in the Q1 selection.
- Species-level means cover the 69 manually confirmed species (the thesis says 70 because one species was spelled in two ways in the annotation file). Pooled precision also includes species reported by BirdNET only (138 species, 774 detections at overlap 0 s).
- `manuali_klausits/manual.xlsx` has been replaced with the final version (4574 annotations). The thesis text mentions 4431 annotations. 143 annotations in 15 Q1_M4 recordings were added later and lie in the excluded block, so 4431 annotations are used in the analysis. All recalculated files in `rezultati/` were produced by running `5_kludu_matrica.R` with this file.
- The GLMM results in `GLMM/` are still based on the faulty data and are not valid. The thresholds have been determined again with a different method (see the next section).

### Species thresholds on the BirdNET confidence scale

The thresholds in `GLMM/` and in Appendix 5 of the thesis should not be used, for two reasons:

1. **Data.** For the 13 modelled species, 51 % of the false positives came from sites outside Q1, while no true positives did. The model could therefore separate sites rather than correct and incorrect detections.
2. **Scale.** `6_GLMM.R` sets the threshold on the probability predicted by the GLMM, not on the BirdNET confidence value. The thesis wrongly calls these numbers (0.0003–0.3186) confidence thresholds, and they cannot be used to filter BirdNET detections.

`7_sliekshni_confidence.R` sets thresholds directly on the BirdNET confidence scale, using the corrected data, the Youden index and cross-validation (5 folds, 200 repeats, each recording always in a single fold). It covers the 10 species that still meet the selection criteria of the thesis. Eurasian coot, great tit and Eurasian treecreeper have only 8 false positives left (at least 10 are required).

| Species | Threshold (95 % interval) | Precision without → with threshold | Sensitivity without → with threshold | F1 without → with threshold |
|---|---|---|---|---|
| Common reed bunting | 0.30 (0.21–0.33) | 93 → 98 % | 59 → 40 % | 0.73 → 0.56 |
| Common rosefinch | 0.30 (0.15–0.38) | 59 → 97 % | 77 → 68 % | 0.67 → 0.80 |
| Eurasian blue tit | 0.27 (0.15–0.35) | 80 → 94 % | 41 → 29 % | 0.54 → 0.44 |
| Savi's warbler | 0.21 (0.14–0.34) | 64 → 92 % | 48 → 27 % | 0.55 → 0.42 |
| Great reed warbler | 0.19 (0.15–0.33) | 78 → 91 % | 35 → 21 % | 0.48 → 0.35 |
| Eurasian reed warbler | 0.31 (0.15–0.39) | 81 → 90 % | 66 → 36 % | 0.73 → 0.52 |
| Common blackbird | 0.17 (0.14–0.24) | 77 → 89 % | 23 → 15 % | 0.36 → 0.26 |
| Sedge warbler | 0.31 (0.15–0.57) | 76 → 89 % | 73 → 51 % | 0.75 → 0.65 |
| Mallard | 0.28 (0.14–0.36) | 73 → 88 % | 75 → 49 % | 0.74 → 0.63 |
| Common chiffchaff | 0.23 (0.11–0.85) | 78 → 82 % | 51 → 32 % | 0.62 → 0.46 |

"Without threshold" means all detections with confidence ≥ 0.1. Sensitivity is the share of manual annotations that BirdNET finds, so F1 here also counts the vocalizations that BirdNET missed. The GLMM part of the thesis did not include them, and the F1 values are not directly comparable.

Effect on the conclusions of the thesis:

- **Conclusion 4** (F1 > 0.98 for Savi's warbler and common reed bunting) is not supported by the corrected data. The highest F1 with a threshold is 0.80 (common rosefinch).
- **Conclusion 5** (a universal threshold is not justified) is not supported by these data. One shared threshold of 0.23 gives a mean precision of 91.7 %, species-specific thresholds 90.7 %.
- **Conclusion 6** (meta model information improves classification in 69.2 % of cases) is not supported. AIC improves by more than 2 for two of the 10 species (Eurasian reed warbler and great reed warbler). The meta model is still useful in another way: as a filter before the analysis that removes species not expected at the site.

Pooled precision for all species reported by BirdNET (overlap 0 s) when only detections with a meta model probability of ≥ 0.03 are kept:

| Filter | confidence ≥ 0.1 | ≥ 0.23 | ≥ 0.5 | ≥ 0.7 | Species removed | True positives lost |
|---|---|---|---|---|---|---|
| No filter | 41.8 % | 63.1 % | 82.0 % | 88.8 % | – | – |
| Site | 45.1 % | 68.2 % | 87.0 % | 91.8 % | 20 | 1 of 2262 |
| Site and week | 47.3 % | 70.5 % | 89.0 % | 93.5 % | 32 | 3 of 2262 |

The limit of 0.03 was not tuned on these data. The filter does not remove species that are possible at the site but that BirdNET reports wrongly (for example lesser spotted woodpecker and spotted crake).

Limitations: only Q1 recordings were used. For some species the true positives come from very few recordings (6 for Savi's warbler, 9 for common rosefinch), so the thresholds are provisional. For common chiffchaff, confidence hardly separates correct from incorrect detections (AUC 0.57), and its threshold is not reliable.

Šis repozitorijs satur komandu rindas un interneta saites ievades datiem mana bakalaura darba gaitas un rezultātu reproducēšanai. Repozitorijs satur visas darbā izmantotās komandu rindas un to rezultātā radītos produktus vai to interneta saites.

## Repozitorija saturs

### R skripti

- **`1_poligonu_atlase.R`**  
  - Niedrāju atlase un izloze.
  - Nepieciešamie ievades dati/faili:
    - LULC klašu klasifikators Latvijas teritorijai (2024. gads, 10x10 m) (Fails pieejams DataVerseLV repozitorijā [https://doi.org/10.71782/DATA/FGYBPI](https://doi.org/10.71782/DATA/FGYBPI))
    - [/IevadesDati/riga_35km_radius.gpkg](./IevadesDati/riga_35km_radius.gpkg)
    - [/IevadesDati/riga_sadalijums.gpkg](./IevadesDati/riga_sadalijums.gpkg)
  
  - Komandu rindā iegūtie faili:
    - [/IevadesDati/poligoni_720730.gpkg](./IevadesDati/poligoni_720730.gpkg)



- **`2_birdnet_proto_meta.R`**  
  - Proto un meta modeļu palaišana.
  - Nepieciešamie ievades dati/faili:
    - [Arbimon projekts un ieraksti](https://arbimon.org/p/niedraju-putni-bakalaurs/insights/) (Failu piekļūšanai nepieciešams sazināties ar darba autoru)
    - Visi `metadati/recordings.XXXX.csv` faili
    - [/metadati/sites.0001.csv](./metadati/sites.0001.csv)
  
  - Komandu rindā iegūtie faili:
    - Visi `proto/all_results_QX_XX.csv` faili (Iegūtās kolonnas:  start,  end,  scientific_name,  common_name,  confidence,  audio_path,  audio_file,  quadrant,  mic_type,  site_id,  record_id,  datetime,  datetime_utc, overlap)
    - [/rezultati/BirdnetR_meta_sites.csv](./rezultati/BirdnetR_meta_sites.csv)
    - [/rezultati/BirdnetR_meta_sites_week.csv](./rezultati/BirdnetR_meta_sites_week.csv)


 
- **`3_pievienot_meta__info.R`**  
  - Proto, meta ar lokācijas un metas ar lokācijas un laika modeļu apvienošana. Papildināšana ar informāciju ar Latvijā fiksētajām sugām.
  - Nepieciešamie ievades dati/faili:
    - Visi `proto/all_results_QX_XX.csv` faili kas iegūti pēc `2_birdnet_proto_meta.R`
    - [/rezultati/BirdnetR_meta_sites.csv](./rezultati/BirdnetR_meta_sites.csv)
    - [/rezultati/BirdnetR_meta_sites_week.csv](./rezultati/BirdnetR_meta_sites_week.csv)
    - [/rezultati/BirdnetR_meta_latvia.csv](./rezultati/BirdnetR_meta_latvia.csv)
   
  - Komandu rindā iegūtie faili:
    - Visi `proto/qX_XX.csv` faili (Papildus iegūtās kolonnas: site_confidence, week, site_week_confidence, latvia)

 



- **`4_ierakstu_atlase.R`**  
  - Stratificēta ierakstu atlase (nedēļa × stunda × kvadrants × mikrofons) ar saullēkta/saulrieta periodu papildatlasi.
  - Nepieciešamie ievades dati/faili:
    - Visi `metadati/recordings.XXXX.csv` faili
    - [/metadati/sites.0001.csv](./metadati/sites.0001.csv)
    - Visi veikto ierakstu audio faili
   
  - Komandu rindā iegūtie faili:
    - [/rezultati/ierakstu_atlase.csv](./rezultati/ierakstu_atlase.csv)
    - [/rezultati/heatmap_overall.png](./rezultati/heatmap_overall.png)
    - [/rezultati/heatmap_faceted.png](./rezultati/heatmap_faceted.png)
   


- **`5_kludu_matrica.R`**  
  - Salīdzina BirdNet un manuāli klausīto ierakstu detekcijas pēc laika pārklāšanās, aprēķina precision/recall/F1 pa overlap vērtībām.
  - Nepieciešamie ievades dati/faili:
    - Visi `proto/qX_XX.csv` faili (Faili pieejami DataVerseLV repozitorijā [https://doi.org/10.71782/DATA/FGYBPI](https://doi.org/10.71782/DATA/FGYBPI))
    - [/manuali_klausits/manual.xlsx](./manuali_klausits/manual.xlsx)
    - [/rezultati/ierakstu_atlase.csv](./rezultati/ierakstu_atlase.csv)
   
  - Komandu rindā iegūtie faili:
    - [/rezultati/klausitie_ieraksti.csv](./rezultati/klausitie_ieraksti.csv)
    - [/rezultati/TP_FP_FN_rezultati.csv](./rezultati/TP_FP_FN_rezultati.csv)
    - [/rezultati/TP_FP_FN_salidzinajums.csv](./rezultati/TP_FP_FN_salidzinajums.csv)
    - [/rezultati/metrika_pa_sugam.csv](./rezultati/metrika_pa_sugam.csv)
    - [/rezultati/metriku_statistika.csv](./rezultati/metriku_statistika.csv)
    - [/rezultati/violin_plot_metriku.png](./rezultati/violin_plot_metriku.png)
   



- **`6_GLMM.R`**
- Standartizēti GLMM koeficienti sugu-specifiskiem BirdNET confidence threshold ar meta parametriem.
  - Nepieciešamie ievades dati/faili:
    - [/rezultati/TP_FP_FN_rezultati.csv](./rezultati/TP_FP_FN_rezultati.csv)
   
  - Komandu rindā iegūtie faili:
    - [/GLMM/glmm_scaling_parameters.csv](./GLMM/glmm_scaling_parameters.csv)
    - [/GLMM/glmm_performance.csv](./GLMM/glmm_performance.csv)
    - [/GLMM/glmm_final_coefficients_SCALED.csv](./GLMM/glmm_final_coefficients_SCALED.csv)
    - [/GLMM/glmm_user_guide.csv](./GLMM/glmm_user_guide.csv)
    - [/GLMM/glmm_model_comparison_f1.png](./GLMM/glmm_model_comparison_f1.png)
    - [/GLMM/glmm_species_performance.png](./GLMM/glmm_species_performance.png)



- **`7_sliekshni_confidence.R`**  
  - Sugu sliekšņi BirdNET confidence skalā ar krustenisko validāciju, kopīga sliekšņa un GLMM modeļu salīdzinājums, meta modelis kā filtrs. Aizstāj `6_GLMM.R` sliekšņus.
  - Nepieciešamie ievades dati/faili:
    - [/rezultati/TP_FP_FN_rezultati.csv](./rezultati/TP_FP_FN_rezultati.csv)
    - [/rezultati/klausitie_ieraksti.csv](./rezultati/klausitie_ieraksti.csv)
    - [/rezultati/ierakstu_atlase.csv](./rezultati/ierakstu_atlase.csv)
    - [/manuali_klausits/manual.xlsx](./manuali_klausits/manual.xlsx)
   
  - Komandu rindā iegūtie faili:
    - [/sliekshni_confidence/sliekshni_confidence.csv](./sliekshni_confidence/sliekshni_confidence.csv)
    - [/sliekshni_confidence/kopigs_pret_sugu_slieksni.csv](./sliekshni_confidence/kopigs_pret_sugu_slieksni.csv)
    - [/sliekshni_confidence/glmm_modelu_salidzinajums.csv](./sliekshni_confidence/glmm_modelu_salidzinajums.csv)
    - [/sliekshni_confidence/meta_filtrs.csv](./sliekshni_confidence/meta_filtrs.csv)




### [IevadesDati/](./IevadesDati/)
Satur .gpkg ievades datus, niedrāju poligonu atlasei un izlozei.

### [metadati/](./metadati/)
Satur ievades datus BirdNet modeļa vajadzībām.

### [manuali_klausits/](./manuali_klausits/)
Satur patstāvīgi noteikto putnu sarakstu.

### [rezultati/](./rezultati/)
Satur datus un vizuālos materiālus par iegūtajiem rezultātiem no komandu rindām.

### [GLMM/](./GLMM/)
Satur iegūtos rezultātus no GLMM analīzes (nav derīgi, skat. Labojumu).

### [sliekshni_confidence/](./sliekshni_confidence/)
Satur sugu sliekšņus BirdNET confidence skalā.

### [proto/](./proto/)
Satur iegūtos rezultātus no GLMM analīzes.

##

Visas komandu rindas šajā repozitorijā ir pārbaudītas 2026-05-18 pieejamajā versijā.
