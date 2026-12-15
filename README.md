
# Materiāli "BIRDNET KLASIFIKATORA PRECIZITĀTES NOVĒRTĒJUMS NIEDRĀJU PUTNU PASĪVĀ AKUSTISKAJĀ MONITORINGĀ" reproducēšanai

## Labojums (2026. gada decembris)

Skriptā `5_kludu_matrica.R` bija kļūda: BirdNet detekcijas tika atlasītas tikai pēc faila nosaukuma (laika zīmoga, kas atkārtojas starp ierīcēm), tāpēc kā viltus pozitīvas tika ieskaitītas arī detekcijas no ierakstiem, kas nav manuāli klausīti. Skripts ir izlabots (atlase pēc `audio_file` un `site_id`), un mapē `rezultati/` ir pārrēķināti faili `metrika_pa_sugam.csv`, `TP_FP_FN_rezultati.csv`, `TP_FP_FN_salidzinajums.csv`, `metriku_statistika.csv` un `violin_plot_metriku.png`. Precizitātes un F1 rādītāji bakalaura darba tekstā ir aprēķināti ar kļūdaino skriptu; labotās vērtības ir šajā tabulā.

| Rādītājs (pārklāšanās 0 s) | Bakalaura darbā | Labots |
|---|---|---|
| Kopējā precizitāte | 9,8 % | 41,8 % |
| Kopējā jutība | 48,7 % | 48,9 % |
| Vidējā precizitāte starp sugām | 12,5 % | 47,4 % |
| Vidējā jutība starp sugām | 57,1 % | 58,3 % |
| Vidējais F1 starp sugām | 17,8 % | 43,8 % |

Ar BirdNet confidence slieksni ≥ 0,5 kopējā precizitāte ir 82,0 %, ar slieksni ≥ 0,7 tā ir 88,8 %.

Pārrēķina pieņēmumi un ierobežojumi:

- Par manuāli klausītiem uzskatīti 818 Q1 ieraksti ([/rezultati/klausitie_ieraksti.csv](./rezultati/klausitie_ieraksti.csv)), nevis 878. 60 Q1_M4 ierakstos no 2025. gada 24. maija nav nevienas manuālas atzīmes, lai gan BirdNet tajos nosaka sugas ar augstu confidence, tāpēc tie uzskatīti par nenoklausītiem. Ja arī šos ierakstus ieskaita kā klausītus, kopējā precizitāte ir 35,0 %.
- 20 manuālajām atzīmēm bija kļūdaini ievadīts `site_id`. Tās piesaistītas ierakstam, kas ar šādu faila nosaukumu ir klausīto ierakstu sarakstā.
- Sugu līmeņa vidējie rādītāji aprēķināti 69 manuāli konstatētajām sugām. Kopējā precizitātē iekļautas arī sugas, ko noteica tikai BirdNet (138 sugas, 774 detekcijas pie pārklāšanās 0 s).
- Fails `manuali_klausits/manual.xlsx` šajā repozitorijā ir agrāka versija (3923 atzīmes, 61 suga). Darbā izmantota galīgā versija (4431 atzīmes, 70 sugas). Pārrēķins veikts no galīgās versijas TP un FN atzīmēm sākotnējā `TP_FP_FN_rezultati.csv` failā un no neapstrādātajiem BirdNet datiem ([/labojums_2026-12/parrekins.py](./labojums_2026-12/parrekins.py)). Sākotnējos rezultātos ir 69 no darbā minētajām 70 manuāli konstatētajām sugām, tāpēc trūkstošās sugas atzīmes nav iekļautas arī pārrēķinā.
- GLMM rezultāti mapē `GLMM/` joprojām balstīti uz kļūdainajiem datiem. Tie nav derīgi un nav pārrēķināti.

## Correction (December 2026)

`5_kludu_matrica.R` contained an error: BirdNET detections were filtered by file name only (a timestamp shared between devices), so detections from recordings that were never manually annotated were counted as false positives. The script is fixed (filtering by `audio_file` and `site_id`), and `metrika_pa_sugam.csv`, `TP_FP_FN_rezultati.csv`, `TP_FP_FN_salidzinajums.csv`, `metriku_statistika.csv` and `violin_plot_metriku.png` in `rezultati/` have been recalculated. The precision and F1 values in the thesis text were computed with the faulty script; the corrected values are in this table.

| Metric (overlap 0 s) | In the thesis | Corrected |
|---|---|---|
| Pooled precision | 9.8 % | 41.8 % |
| Pooled sensitivity | 48.7 % | 48.9 % |
| Mean precision across species | 12.5 % | 47.4 % |
| Mean sensitivity across species | 57.1 % | 58.3 % |
| Mean F1 across species | 17.8 % | 43.8 % |

With a BirdNET confidence threshold of ≥ 0.5 the pooled precision is 82.0 %, and with ≥ 0.7 it is 88.8 %.

Assumptions and limitations of the recalculation:

- 818 Q1 recordings are treated as manually annotated ([/rezultati/klausitie_ieraksti.csv](./rezultati/klausitie_ieraksti.csv)), not 878. The 60 Q1_M4 recordings from 24 May 2025 onwards have no manual annotations although BirdNET reports species there with high confidence, so they are treated as not annotated. If they are counted as annotated, the pooled precision is 35.0 %.
- 20 manual annotations had a mistyped `site_id`. They were assigned to the recording with the same file name that is in the list of annotated recordings.
- Species-level means cover the 69 manually confirmed species. Pooled precision also includes species reported by BirdNET only (138 species, 774 detections at overlap 0 s).
- `manuali_klausits/manual.xlsx` in this repository is an earlier version (3923 annotations, 61 species). The thesis used the final version (4431 annotations, 70 species). The recalculation uses the TP and FN labels of the final version from the original `TP_FP_FN_rezultati.csv` together with the raw BirdNET outputs ([/labojums_2026-12/parrekins.py](./labojums_2026-12/parrekins.py)). The original results contain 69 of the 70 manually confirmed species mentioned in the thesis, so the annotations of the missing species are not part of the recalculation either.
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
