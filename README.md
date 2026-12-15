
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
- GLMM rezultāti mapē `GLMM/` joprojām balstīti uz kļūdainajiem datiem. Tie nav derīgi un nav pārrēķināti.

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
- The GLMM results in `GLMM/` are still based on the faulty data. They are not valid and have not been recalculated.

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




### [IevadesDati/](./IevadesDati/)
Satur .gpkg ievades datus, niedrāju poligonu atlasei un izlozei.

### [metadati/](./metadati/)
Satur ievades datus BirdNet modeļa vajadzībām.

### [manuali_klausits/](./manuali_klausits/)
Satur patstāvīgi noteikto putnu sarakstu.

### [rezultati/](./rezultati/)
Satur datus un vizuālos materiālus par iegūtajiem rezultātiem no komandu rindām.

### [GLMM/](./GLMM/)
Satur iegūtos rezultātus no GLMM analīzes.

### [proto/](./proto/)
Satur iegūtos rezultātus no GLMM analīzes.

##

Visas komandu rindas šajā repozitorijā ir pārbaudītas 2026-05-18 pieejamajā versijā.
