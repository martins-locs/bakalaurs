# Šie rezultāti nav derīgi

Neizmantojiet šīs mapes sliekšņus, arī ne `user_guide.csv`. Mape saglabāta tikai tāpēc, ka uz to atsaucas bakalaura darbs.

- **Dati.** Modeļi trenēti ar kļūdainiem datiem: kā viltus pozitīvas ieskaitītas arī detekcijas no ierakstiem, kas nav manuāli klausīti.
- **Skala.** Kolonnā `threshold` ir GLMM prognozētās varbūtības slieksnis, nevis BirdNET confidence. Ar to nevar filtrēt BirdNET detekcijas.

Aktuālie (provizoriskie) sliekšņi: [/sliekshni_confidence/sliekshni_confidence.csv](../sliekshni_confidence/sliekshni_confidence.csv). Skaidrojums: [galvenais README](../README.md).

# These results are not valid

Do not use the thresholds in this folder, including `user_guide.csv`. The folder is kept only because the thesis refers to it.

- **Data.** The models were trained on faulty data: detections from recordings that were never manually annotated were counted as false positives.
- **Scale.** The `threshold` column is a threshold on the probability predicted by the GLMM, not on BirdNET confidence. It cannot be used to filter BirdNET detections.

Current (provisional) thresholds: [/sliekshni_confidence/sliekshni_confidence.csv](../sliekshni_confidence/sliekshni_confidence.csv). Explanation: [main README](../README.md).
