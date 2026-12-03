# Code-Review: PEB-Multiverse vs. Präregistrierung & Todo-Liste

Stand: 25.11.2026, Gesamt-Check am 01.12.2026 (→ Teil 9) · geprüft: `PEB_mainscript.R`, `hajcak_matching.R`, `run_meta_analysis.R`, `effect_size_extraction.R`, `generate_*.R`, `sample_description.R`, `data/RSI_responseopt_ACDC.xlsx`, Struktur von `data/acdc.db` (nur lesend).

**Am Code wurde nichts geändert.** Alle Code-Stücke unten sind Vorschläge.

Legende: 🔴 = falsche Ergebnisse oder Skript läuft nicht · 🟠 = Abweichung von der Präregistrierung oder fehlender Teil · 🟡 = Aufräumen / Lesbarkeit · ❓ = Entscheidung nötig

---

## Teil 0 – Blocker: Das Skript läuft gerade nicht durch

### 0.1 🔴 Syntaxfehler in Block 1 (`PEB_mainscript.R:121–127`)
In Zeile 124 ist das `) %>%` auskommentiert, das das `mutate()` schließt. Dadurch stößt R in Zeile 127 auf `group_by` und bricht mit „unerwartetes Symbol“ ab. Das habe ich mit `parse()` geprüft.

**Lösung:** Hinter `"log" ~ log(rt))` ein `) %>%` setzen und die drei Kommentarzeilen von Sven löschen. Unendliche Werte können nicht entstehen, weil `rt > 0` bereits vorher erzwungen wird.

### 0.2 🔴 Falscher Dateiname beim `source()` (`PEB_mainscript.R:28`)
Das Skript lädt `hajcak_matching2.R`, die Datei heißt aber `hajcak_matching.R`. **Lösung:** `source("match_trials_hajcak.R")` (neue Funktion, siehe Teil 4) und Zeile 296 auf `match_trials_hajcak(df_n7)` umstellen.

---

## Teil 1 – Daten & Datenqualität (deine Todos 2, 3, 4)

### 1.1 🟠 Datenbank-Version (Präregistrierung: Stand 1.10.2026)
`data/acdc.db` ist vom **23.07.** Laut Präregistrierung muss die Version vom 1. Oktober 2026 verwendet werden.
- Die Oktober-Version besorgen, z. B. über Sven, und das Datum oder den Commit-Hash der DB im Paper und in der README festhalten.
- Danach alle Prüfungen aus 1.2–1.6 wiederholen, denn neue Datensätze können neue Codes mitbringen.

### 1.2 🔴 Fehlende Antworten und Missing-Codes (Todo 4: Non-Responder)
In der DB gibt es mehrere Kodierungen für „keine gültige Antwort“. Die aktuelle Aufbereitung (`PEB_mainscript.R:80–82`) erkennt nur einen Teil davon:

| Muster | Wo | Was der Code aktuell macht | Problem |
|---|---|---|---|
| `rt = 3.4e+38` (Float-Maximum = Missing-Code) bei `accuracy = 0` | DS 10–13 (230 Trials) | wird zu `rt*1000`, gilt als **Fehler mit gigantischer RT** | In allen Universes mit Node 1 = „no“ verzerrt das jeden Mittelwert und jede SD, auch Node 3 und Node 5. |
| `rt <= 0` bei `accuracy = 0` | v. a. DS 2 (1319), DS 3 (416), weitere vereinzelt | RT → NA, aber **zählt als Fehler** | Wahrscheinlich Auslasser. Die erzeugen dann „Post-Error“-Trials, obwohl kein Fehler gemacht wurde. |
| `accuracy = -2 / -3` (rt = 3) | DS 14–16 (204 Trials) | accuracy → NA | ok, die Sequenz wird unterbrochen. Sollte aber bewusst als Non-Response markiert werden. |
| `accuracy = NA` / `rt = NA` | verstreut (~10.000 / ~18.000) | bleibt NA | ok |

**Dein Ansatz (geklärt):** Die RT wird NA, wenn `rt <= 0` ist (das macht der Code schon) oder über einer Obergrenze liegt (die fehlt noch). Danach gilt: **RT = NA → Accuracy = NA**, damit ist der Trial ein Non-Responder. Damit zählen auch die `rt <= 0`-Trials aus DS 2/3 nicht mehr als Fehler. Die Zeilen bleiben erhalten, die Trial-Abfolge stimmt also weiterhin.

Vorschlag zur Umsetzung, symmetrisch: Auch bei ungültiger Accuracy (−2/−3) wird die RT zu NA.
```r
raw_data <- raw_data %>%
  mutate(
    rt       = ifelse(rt > 0 & rt < 100, rt * 1000, NA),             # < 100 s fängt den Missing-Code 3.4e38 ab
    accuracy = ifelse(accuracy %in% c(0, 1) & !is.na(rt), accuracy, NA),  # ggf. as.integer() für 0L/1L (Todo 2)
    rt       = ifelse(is.na(accuracy), NA, rt)
  ) %>%
  mutate(unique_subject = ...)   # ab hier wie bisher
```
- **Muss vor** dem Block mit `lag()` und `lead()` stehen. Das ist im Skript bereits der Fall.
- Die Grenze von 100 s soll nur Missing-Codes abfangen. Echte RTs liegen in der DB bei höchstens etwa 2 s.
- **Restpunkt:** Ein Non-Response-Trial kann unter Node 6 = „none“ selbst als Post-Error- oder Kontroll-Trial markiert werden. Beim Mitteln fällt er wegen `na.rm` raus, beim Zählen für Node 8 aber nicht. → In Block 5 (`PEB_mainscript.R:304`) `& !is.na(accuracy)` mit in den Filter nehmen.

❓ **Prüfen (optional):** Was bedeuten `rt <= 0` in DS 2/3 genau, also Auslasser oder vorzeitige Antworten? Für den Code ist das egal, weil beide zu Non-Response werden. Fürs Paper ist es aber eine schöne Zusatzinfo.

### 1.3 ✅ Datensatz 17 – erledigt
Die Notiz im Excel deutete auf künstliche Fehler-RTs hin. Du hast DS 17 überprüft, und das trifft nicht zu. Es gibt hier nichts zu tun. Die Notiz im Excel könntest du noch anpassen, damit sie später nicht verwirrt.

### 1.4 🟡 RT-Einheit absichern
`rt * 1000` setzt voraus, dass alle Datensätze in Sekunden vorliegen. Aktuell stimmt das: Das Maximum liegt bei etwa 2 s, abgesehen von den Missing-Codes. Neue Datensätze in der Oktober-Version könnten aber in ms vorliegen. Eine kleine Prüfung direkt nach dem Laden hilft:
```r
rt_check <- raw_data %>% group_by(dataset_id) %>% summarise(med = median(rt, na.rm = TRUE))
stopifnot(all(rt_check$med < 10))   # alles in Sekunden?
```

### 1.5 🟠 Ratewahrscheinlichkeit für Node 4 (Todo 3)
Die Antwortoptionen stehen in `data/RSI_responseopt_ACDC.xlsx`, für 64 Datensätze: 2 Optionen = 20 DS, 3 = 24, 4 = 16, 5 = 3.
- **Offen:** DS 4 („?“, Kategorie „other“ nicht rekonstruierbar) und DS 14 („Kathrin fragen?“).
- Einlesen und an die Subject-Summaries anhängen. Dafür die bereinigte Datei verwenden, mit Check und Fallback, siehe **9.3**:
```r
chance_levels <- readxl::read_excel("data/ACDC_dataset_info.xlsx") %>%
  transmute(dataset_id, chance = 1 / num_response_options)
```
- Im Paper als **Abweichung** kennzeichnen: In der Präregistrierung steht „< 50 %“. Wichtig für die Begründung: Bei 4 oder 5 Optionen ist die Rategrenze (25 % bzw. 20 %) deutlich lockerer als 50 %.

### 1.6 ❓ Task-Typen „other“ und „negative priming“
Die DB enthält neben Stroop (37 DS), Flanker (14) und Simon (7) auch **„other“ (5 DS)** und **„negative priming“ (1 DS)**.
- Hauptanalyse: Laut Präregistrierung gibt es keine Einschränkung, die Datensätze bleiben also drin.
- Explorative Meta-Regression: Die Präregistrierung nennt nur drei Stufen. Aktuell landen die zusätzlichen Tasks als eigene Stufen im Modell, ihre EMMs werden aber nicht ausgelesen. Ihr müsst entscheiden: zu einer Stufe „other“ zusammenfassen und mitschätzen, oder für die Moderatoranalyse ausschließen. Ich würde ausschließen und das berichten.

### 1.7 🟡 Filter `publication_id > 0`
Kurz prüfen, dass damit tatsächlich **alle** Datensätze geladen werden, so wie präregistriert:
```r
length(unique(raw_data$dataset_id))  # sollte = Anzahl DS in der DB sein (aktuell 64)
```

---

## Teil 2 – Preprocessing-Nodes (1–5, 8)

### 2.1 🟡 Node-Namen ≠ Nummern der Präregistrierung
Im Code heißen die Nodes anders als in der Präregistrierung:

| Präregistrierung | im Code |
|---|---|
| Node 6 (Trial-Eligibility) | `node7_restrictions` |
| Node 7 (Trial-Definition) | `node8_trial_def` |
| Node 8 (min. 10 PE-Trials) | `node6_trial_count` |

Die Kommentare im Code („BLOCK 3: Node 6“) passen wiederum zur Präregistrierung. Das führt beim Berichten und in den Plots leicht zu Fehlern.
**Lösung:** Umbenennen in z. B. `n6_eligibility`, `n7_trial_def`, `n8_min_pe` und in allen Plot- und Summary-Skripten nachziehen.

### 2.2 🔴 Node 2: Die Transformation fließt nicht in die Effektstärke ein

> ✅ **Entscheidung (01.12.):** Wenn bei Node 2 „log“ gewählt ist, wird **durchgängig mit den transformierten RTs (`target_rt`)** gearbeitet.
>
> **Noch zu ändern:**
> - [ ] `run_meta_analysis.R:10`: `mean(rt, …)` → `mean(target_rt, na.rm = TRUE)`. Damit wird dz im log-Zweig auf log-RT berechnet.
> - [ ] `PEB_mainscript.R:296`: `"matching" ~ match_trials_hajcak(df_n7)`. Die Funktion nutzt jetzt standardmäßig `target_rt`, ein zusätzliches Argument ist nicht nötig.
> - [ ] Wenn PEA eingebaut wird (Teil 6): Für PES `run_meta_analysis(df_clean, "target_rt")` verwenden, so wie im Vorschlag dort.
> - [ ] Im Methodenteil festhalten: Im log-Zweig beruhen Ausreißer-Entfernung (Node 3), Matching (Node 7) und dz alle auf log-RT.
>
> **Bleibt bewusst auf untransformierten RTs, so wie präregistriert:**
> - Node 1 (150 / 2000 ms): `rt`
> - Node 5 (Personen-Ausschluss über mittlere RT): `rt` (*„untransformed RT-averages“*)
>
> ✔️ Schon erledigt: In `match_trials_hajcak.R` ist der Standard jetzt `rt_var = "target_rt"`. Node 3 nutzt bereits `target_rt`.
>
> *Optional:* Für die Beschreibung im Paper zusätzlich den rohen PES-Wert in ms berichten (Mittelwert der Differenzen auf `rt`). Das ist anschaulicher, aber kein Teil der präregistrierten Analyse.

**Ursprünglicher Befund:**
Node 2 erzeugt `target_rt`. Diese Spalte wird aber **nur in Node 3** verwendet, für die ±3-SD-Grenzen innerhalb jeder Person. `run_meta_analysis()` mittelt danach wieder die untransformierte `rt` (`run_meta_analysis.R:10`).
**Folge:** Die Universes „none“ und „log“ unterscheiden sich nur darin, **welche Trials Node 3 entfernt**. dz wird immer in Millisekunden berechnet. Wer im Specification-Curve-Plot „log“ liest, würde aber annehmen, dass dz auf log-RTs beruht.
Die Präregistrierung nennt Node 2 „RT data transformation“ und gibt als Ergebnis dz aus RT-Differenzen an. Ich lese das so, dass im log-Zweig auch dz auf log-RT berechnet werden soll.
**Lösung (wenn ihr zustimmt):** Eine Zeile in `run_meta_analysis.R:10`:
```r
summarise(mean_rt = mean(target_rt, na.rm = TRUE), .groups = "drop")
```
Node 5 bleibt auf der untransformierten `rt`, wie präregistriert. Falls ihr bewusst wollt, dass log nur die Ausreißer-Entfernung beeinflusst, ist das auch vertretbar. Dann muss es aber genau so im Paper stehen.

### 2.3 🟡 Node 3 – passt
Mittelwert und SD werden nur über Trials berechnet, die Node 1 überstanden haben. Das ist korrekt sequenziell. Kleinigkeit: Ein `group_by(unique_subject)` reicht. Da jeder Datensatz genau einen Task hat, ist `unique_subject` eindeutig. Das habe ich in der DB geprüft.

### 2.4 🔴 Nodes 4 & 5: Grenzen werden über **alle Datensätze gepoolt**
`grand_acc_mean/sd` und `grand_rt_mean/sd` (`PEB_mainscript.R:154–159`) werden über alle Personen aller Datensätze berechnet. Bei den sehr unterschiedlichen RT-Niveaus zwischen Tasks und Studien schließt ±3 SD dann vor allem ganze „langsame Datensätze“ aus statt einzelner Ausreißer.
**Lösung:** Mittelwert und SD **pro Datensatz** berechnen (`group_by(dataset_id)`).

### 2.5 🔴 Node 5 nicht sequenziell (dein Todo zu Node 5)
Zwei Probleme:
1. `subject_summaries` filtert nur `rt_abs_valid` (Node 1), **nicht** `rt_within_valid` (Node 3). Der Personen-Mittelwert enthält also Trials, die bereits ausgeschlossen sind.
2. Die Grenzen für Node 5 werden vor dem Ausschluss in Node 4 berechnet. Personen, die in Node 4 rausfallen, beeinflussen also noch die Grenzen für Node 5.

### 2.6 🟠 Node 4: Ratewahrscheinlichkeit und strikt „>“
Aktuell steht dort `subj_acc >= 0.50`. Laut deinem Todo soll es `subj_acc > chance` sein.

**Vorschlag für Block 2 als Ganzes**, der 2.4–2.6 auf einmal löst:
```r
subject_summaries <- df_flags %>%
  filter(rt_eligible) %>%                                  # nach Node 1 UND 3
  group_by(dataset_id, unique_subject) %>%
  summarise(subj_acc = mean(accuracy, na.rm = TRUE),
            subj_mean_rt = mean(rt, na.rm = TRUE), .groups = "drop") %>%   # untransformiert, wie präregistriert
  left_join(chance_levels, by = "dataset_id")

# kleine Helfer: ±3 SD innerhalb des Datensatzes (bei SD = NA, z.B. 1 Person, nichts ausschließen)
within_3sd <- function(x) { s <- sd(x); is.na(s) | abs(x - mean(x)) <= 3 * s }

valid_subj_acc <- branch(n4_subj_acc,
  "no"     ~ subject_summaries,
  "chance" ~ subject_summaries %>% filter(subj_acc > chance),
  "sd_3"   ~ subject_summaries %>% group_by(dataset_id) %>% filter(within_3sd(subj_acc)) %>% ungroup(),
  "both"   ~ subject_summaries %>% filter(subj_acc > chance) %>%
                group_by(dataset_id) %>% filter(within_3sd(subj_acc)) %>% ungroup()
)

valid_subj_final <- branch(n5_subj_rt,
  "none" ~ valid_subj_acc,
  "sd_3" ~ valid_subj_acc %>% group_by(dataset_id) %>%        # Grenzen NACH Node 4
              filter(within_3sd(subj_mean_rt)) %>% ungroup()
)
```
❓ Bei „both“: erst Rategrenze, dann ±3 SD auf den verbliebenen Personen, oder beides auf derselben Stichprobe? Ich habe oben die sequenzielle Variante geschrieben. Das ist eure Entscheidung, sie sollte dann aber dokumentiert werden.

### 2.7 🟡 Node 8 – passt
Wird nach allen anderen Ausschlüssen gezählt, so wie präregistriert. Personen ohne einen einzigen PE-Trial fallen bei „min_10“ korrekt raus.

---

## Teil 3 – Trial-Definition (Nodes 6 & 7) – hier liegen die größten Baustellen

### 3.1 🟠 Extended-Ansätze (n = 2, 3): Code ist gewollt, aber nicht wie in der Präregistrierung beschrieben
**Geklärt:** Der Code ist so beabsichtigt. Post-Error ist immer **E+1**, Kontrolle ist **E−n und E+n** (`PEB_mainscript.R:272–294`).

Noch zu tun:
- **Präregistrierung vs. Code:** In der Präregistrierung steht für Option 3–4 *„Post-error: E+n, Control: E−n“*. Im Paper deshalb als Präzisierung oder Abweichung beschreiben und kurz begründen, also warum E+1 vs. Mittel aus E±n.
- **„Durchschnitt“ genau festlegen:** Da beide Trial-Arten als `"control"` markiert werden, mittelt `run_meta_analysis()` über **alle Kontroll-Trials gemeinsam**. Das ist **nicht** der Durchschnitt aus dem Mittelwert von E−n und dem Mittelwert von E+n. Wenn eine Seite mehr Trials hat, z. B. weil E+n häufiger am Blockende fehlt oder durch Eligibility rausfällt, zählt sie stärker.
  - Wenn ihr ein **gleich gewichtetes Mittel beider Seiten** meint: Die Trials getrennt markieren, z. B. `"control_pre"` und `"control_post"`, pro Person beide Mittelwerte bilden und dann `control = (control_pre + control_post) / 2` rechnen.
  - Wenn ihr ein **gepooltes Mittel** meint, kann der Code so bleiben. Dann sollte im Paper „pooled E±n trials“ stehen.
- **Überlappung:** Ein Trial kann gleichzeitig E+1 eines Fehlers und E±n eines anderen Fehlers sein. `case_when` vergibt dann „post_error“ (erste Regel). Das ist vertretbar, sollte aber bewusst so sein (siehe 3.5).

### 3.2 🔴 Trials, die selbst nicht gültig sind, bestimmen den Status ihrer Nachbarn (dein Todo zu Node 6)
Der finale Filter (`PEB_mainscript.R:304`) prüft `rt_eligible` und `subj_eligible` nur für den **Ziel-Trial**. Der **Referenz-Trial** wird nicht geprüft. Das ist der Fehler, auf den sich `acc_lag1 == 0` bzw. `acc_lead1 == 0` bezieht. Beispiel: Ein Fehler mit 15 s RT ist durch Node 1 ausgeschlossen, macht den nächsten Trial aber trotzdem zum Post-Error-Trial.

**Wichtig zu deinem Todo 1 („lag ganz oben“):** Für `accuracy` ist das in Ordnung. Die **Gültigkeit** hängt aber von den Branches ab (Nodes 1 und 3). Die gelaggte Gültigkeit muss deshalb **im Multiverse** nach Block 1 berechnet werden. Das kostet kaum Rechenzeit.

### 3.3 🟠 Node 6 Option 3 (CEX): Bedingungen für die Kontrolle prüfen

> ✅ **Entschieden (03.12.):** Kontrollen unter CEX = **CX-Sequenz**, d. h. der Kontroll-Trial hat einen korrekten Vorgänger, X selbst darf richtig oder falsch sein. Das setzt der bestehende Code (`acc_lag1 == 1` für alle Kontroll-Spalten) bereits für alle Trial-Definitionen um: classic (C X), robust (C X E), extended E−n (C X … E), extended E+n (E C X bzw. E · C X) und matching (über `elig_classic` von C+1).
> **Noch zu tun:**
> - [ ] Im Paper als Abweichung von der Präregistrierung beschreiben (dort wird unter CEX nur der Post-Error-Trial eingeschränkt).
> - [ ] Der Vorgänger „C“ muss auch gültig sein, nicht nur korrekt: In Block 4 `ok_lag1` mitprüfen (siehe 9.4). Sonst zählt z. B. ein korrekter RT-Ausreißer als „C“. Non-Responses sind nach 1.2 automatisch ausgeschlossen, weil ihre Accuracy NA ist.

**Ursprünglicher Befund:**
Da Post-Error immer E+1 ist, passt die CEX-Regel für den Post-Error-Trial (`acc_lag1 == 0 & acc_lag2 == 1`) in allen Trial-Definitionen.
Offen ist die **Kontrolle** unter CEX: Sie bekommt in allen Definitionen eine zusätzliche Bedingung (`acc_lag1 == 1`), die in der Präregistrierung nicht vorkommt. Laut Präregistrierung wird unter CEX nur der Post-Error-Trial eingeschränkt.
- Bei **classic** ist das ohnehin erfüllt, weil C+1 per Definition `acc_lag1 == 1` hat.
- Bei **robust / extended** schließt die Bedingung Kontroll-Trials aus, deren Vorgänger ein Fehler ist. Wenn das gewollt ist, im Paper erwähnen. Sonst `elig_con_* = TRUE` setzen.

### 3.4 ❓ Node 6 Option 4 (CCEC) bei robust / extended
Die Präregistrierung sagt: Nur Trials aus der Sequenz CCEC zählen als Post-Error oder Kontrolle. Für **robust (E−1)** wäre die Kontrolle dann das zweite C in **CC**EC. Dafür müsste auch geprüft werden, dass auf den Fehler ein C folgt (`lead(acc, 2) == 1`). Das fehlt aktuell.
Für extended (E±2, E±3) ist CCEC in der Präregistrierung nicht eindeutig definiert. Ihr müsst festlegen, ob CCEC dort z. B. auf C C E C C bzw. C C C E C C C erweitert wird oder nur für E±1 gilt. Das sollte im Paper stehen.

### 3.5 🟡 Überlappungen (z. B. E C E)
Ein Trial kann gleichzeitig E+1 und E−1 sein. `case_when` nimmt dann die erste Regel, also „post_error“. Das ist vertretbar, sollte aber bewusst so sein und im Methodenteil erwähnt werden.

### 3.6 ❓ Robust: gepaart oder ungepaart?
Aktuell zählt jeder E+1 als Post-Error und jeder E−1 als Kontrolle, unabhängig voneinander. Bei Dutilh et al. werden E−1 und E+1 **um denselben Fehler** verglichen, also nur Fehler, für die beide existieren. Die Präregistrierung lässt das offen. Ich würde gepaart vorgehen, weil das die Idee des Ansatzes ist. Dann muss es aber als Präzisierung dokumentiert werden.

### 3.7 Vorschlag: Nodes 6 und 7 als eine saubere Funktion
> ⚠️ **Hinweis:** Die Skizze unten wurde vor deiner Klärung zu 3.1 geschrieben und geht noch von Post-Error = E+n aus. Wenn du die Funktion nutzen willst: `is_pe` immer mit n = 1 definieren und `is_con` für extended als `lead(accuracy, n) == 0 | lag(accuracy, n) == 0` (ggf. getrennt markiert, siehe 3.1). Die Kernidee bleibt: Branches geben nur Namen zurück, und die Logik steht testbar in einer Funktion.

Statt sieben `elig_*`-Spalten pro Option: Die Branches geben nur den **Namen der Option** zurück, und eine Funktion übernimmt die Logik. Das ist leichter zu testen und lässt sich später für PEA wiederverwenden.

```r
# im Multiverse
restriction <- branch(n6_eligibility, "none" ~ "none", "correct" ~ "correct",
                      "cex" ~ "cex", "ccec" ~ "ccec")
trial_def   <- branch(n7_trial_def, "classic" ~ "classic", "robust" ~ "robust",
                      "extended_e2" ~ "extended_e2", "extended_e3" ~ "extended_e3", "matching" ~ "matching")
df_def <- define_trials(df_flags, restriction, trial_def)
```

```r
# eigene Datei define_trials.R  (Skizze – Logik bitte gemeinsam prüfen!)
define_trials <- function(df, restriction, trial_def) {
  if (trial_def == "matching") return(match_trials_hajcak(df))   # Teil 4

  n <- switch(trial_def, classic = 1, robust = 1, extended_e2 = 2, extended_e3 = 3)

  df %>%
    group_by(unique_subject, block) %>%
    mutate(
      ok = rt_eligible & subj_eligible & !is.na(accuracy),   # Trial gültig?
      # --- Basisdefinition (Node 7) ---
      is_pe  = lag(accuracy, n) == 0 & lag(ok, n) & ok,       # E+n, Fehler selbst gültig
      is_con = if (trial_def == "classic")
                 lag(accuracy, 1) == 1 & lag(ok, 1) & ok      # C+1
               else
                 lead(accuracy, n) == 0 & lead(ok, n) & ok,   # E-n
      # --- Einschränkung (Node 6) ---
      is_pe  = is_pe & case_when(
        restriction == "none"    ~ TRUE,
        restriction == "correct" ~ accuracy == 1,
        restriction == "cex"     ~ lag(accuracy, n + 1) == 1,                 # erster Fehler im Cluster
        restriction == "ccec"    ~ accuracy == 1 & lag(accuracy, n + 1) == 1 & lag(accuracy, n + 2) == 1),
      is_con = is_con & case_when(
        restriction %in% c("none", "cex") ~ TRUE,
        restriction == "correct" ~ accuracy == 1,
        restriction == "ccec"    ~ accuracy == 1 & lag(accuracy, 1) == 1),   # siehe ❓ 3.4
      Trial_Status = case_when(is_pe ~ "post_error", is_con ~ "control")
    ) %>%
    ungroup()
}
```
(Die CCEC-Regeln für n > 1 hängen von deiner Entscheidung bei 3.4 ab. Bei robust zusätzlich ggf. das Pairing aus 3.6 einbauen.)

**Unbedingt testen**, bevor das ins Multiverse kommt: eine Mini-Sequenz von Hand bauen, z. B. `C C E C C E E C C`, die Funktion für alle 4 × 4 Kombinationen laufen lassen und das Ergebnis mit der Erwartung auf Papier vergleichen. Das ist am Ende auch ein guter Anhang bzw. Unit-Test fürs Paper.

---

## Teil 4 – Matching (Hajcak)

### 4.1 🟠 Code 1 oder Code 2 des Kollegen?
Die Präregistrierung beschreibt wörtlich das **schrittweise** Vorgehen: Fehler für Fehler, ohne Zurücklegen, absolute Differenz minimieren. Das ist **Code 1**.
Code 2 (LSAP mit `clue::solve_LSAP`, quadrierte Distanz) ist methodisch eleganter, weicht aber in **zwei** Punkten ab: globale statt schrittweise Zuordnung, quadrierte statt absolute Distanz.
✅ **Entschieden:** Code 2 (LSAP) wird verwendet. → Im Paper als Abweichung begründen (globale statt schrittweise Zuordnung, quadrierte statt absolute Distanz). Optional Code 1 als Robustheitscheck im Anhang.

### 4.2 Was der neue Matching-Code auf jeden Fall leisten muss
Diese Punkte gelten unabhängig von Code 1 oder 2. Prüfe sie, wenn du den Code des Kollegen einbaust. Die aktuelle Funktion erfüllt mehrere davon nicht:
- 🔴 **Blockgrenzen:** E+1 und C+1 dürfen nicht in den nächsten Block fallen. Die aktuelle Funktion hat diese Prüfung bewusst entfernt („Block boundary restriction removed“). Unter Node 6 = „none“ wird dann der erste Trial von Block 2 zum Post-Error-Trial eines Fehlers am Ende von Block 1.
- 🔴 **Gültigkeit:** Fehler E, PE-Trial E+1, Kandidat C und Kontrolle C+1 müssen alle `ok` sein (siehe 3.2). Aktuell prüft die Funktion nur die Eligibility-Flags, nicht die RT- oder Personen-Gültigkeit des Fehlers und des Kandidaten.
- ✅ **Matching-Variable:** entschieden, `target_rt` (siehe 2.2). Das ist in `match_trials_hajcak.R` bereits als Standard eingestellt.

> ✅ **Stand 01.12.:** Die angepasste Funktion des Kollegen liegt als `match_trials_hajcak.R` im Projekt. Mit Testdaten geprüft sind: Blockgrenzen, ungültige Fehler, eindeutige Personen, mehr Fehler als Kandidaten, keine Matches. Im Hauptskript noch `PEB_mainscript.R:28` auf `source("match_trials_hajcak.R")` und Zeile 296 auf `match_trials_hajcak(df_n7)` umstellen. Danach kann `hajcak_matching.R` weg. Offen ist noch, ob der PE-Trial selbst als Kandidat C dienen darf.
- ✅ **Geschwindigkeit:** In der neuen Funktion bereits gelöst (`split()` statt `rbind` in einer Schleife).

---

## Teil 5 – Meta-Analyse (`run_meta_analysis.R`)

### 5.1 🟠 Random Intercept auf Studienebene (Todo 7, „Sonstiges“)
Aktuell wird ein einfaches `rma()` verwendet: ein Zufallseffekt pro Datensatz. In der DB stammen aber **mehrere Datensätze aus derselben Studie** (z. B. `study_id` 30 mit 8 DS, 5 mit 5 DS, 33–36 mit je 3 DS). Die Datensätze sind also nicht unabhängig.
**Lösung:** Ein dreistufiges Modell mit Datensätzen in Studien:
```r
# study_id in der Abfrage ergänzen (columns <- c(..., "study_id")) und bis hierher durchreichen
meta_overall <- rma.mv(yi = yi_dz, V = vi_dz,
                       random = ~ 1 | study_id / dataset_id,
                       data = study_data, method = "REML")
```
❓ „Study level“ = `study_id` (eine Studie mit mehreren Tasks) oder `publication_id`? Ich würde `study_id` nehmen. Kurz mit Sven abstimmen.

### 5.2 🔴 QM-Test testet die falsche Hypothese

**Theorie:** Dasselbe Meta-Regressionsmodell lässt sich auf zwei Arten aufschreiben. Die geschätzten Werte und die Heterogenität sind identisch, nur die **Bedeutung der Koeffizienten** und damit **der QM-Test** unterscheiden sich:

| | Mit Intercept: `~ task_name` | Ohne Intercept: `~ task_name - 1` |
|---|---|---|
| Koeffizienten | b₀ = Flanker (Referenz), b₁ = Simon **minus** Flanker, b₂ = Stroop **minus** Flanker | b₁ = Flanker, b₂ = Simon, b₃ = Stroop (Mittelwerte) |
| QM testet | H₀: b₁ = b₂ = 0 → **„alle Tasks gleich“** | H₀: b₁ = b₂ = b₃ = 0 → **„kein Task hat einen Effekt“** |
| Beantwortet | Moderiert der Task-Typ? ✅ | Gibt es überhaupt PES? |

QM ist ein Wald-χ²-Test über die getesteten Koeffizienten (df = deren Anzahl). `metafor` testet standardmäßig alles **außer** dem Intercept. Der Code nutzt das Modell **ohne** Intercept. Da PES fast immer > 0 ist, wird der Test praktisch immer signifikant, und der „Anteil signifikanter Universes“ wäre fast 100 %, egal ob sich die Tasks unterscheiden. (Nicht verwechseln: **QE** testet die Rest-Heterogenität.)

**Lösung:** Zwei Modelle. Das Modell mit Intercept liefert den Moderator-Test, das ohne Intercept die EMMs mit 95 %-KI. Den Block in `run_meta_analysis.R:55–74` ersetzen:
```r
  # 4. EXPLORATORY ANALYSIS: Meta-Regression by Task Type
  task_data <- study_data %>% filter(task_name %in% c("flanker", "simon", "stroop"))   # siehe 1.6

  na_out    <- c(est = NA, lb = NA, ub = NA)
  emm       <- list(flanker = na_out, simon = na_out, stroop = na_out)
  qm_pvalue <- NA

  if (length(unique(task_data$task_name)) > 1) {

    # (a) Moderator-Test: Modell MIT Intercept -> H0: alle Tasks gleich
    mod_int <- tryCatch(
      rma(yi = yi_dz, vi = vi_dz, mods = ~ task_name, data = task_data, method = "REML"),
      error = function(e) NULL)
    if (!is.null(mod_int)) qm_pvalue <- mod_int$QMp

    # (b) EMMs + 95%-KI: Modell OHNE Intercept -> Koeffizienten = Task-Mittelwerte
    mod_emm <- tryCatch(
      rma(yi = yi_dz, vi = vi_dz, mods = ~ task_name - 1, data = task_data, method = "REML"),
      error = function(e) NULL)
    if (!is.null(mod_emm)) {
      for (t in names(emm)) {
        i <- which(rownames(mod_emm$b) == paste0("task_name", t))
        if (length(i) == 1) emm[[t]] <- c(est = mod_emm$b[i, 1], lb = mod_emm$ci.lb[i], ub = mod_emm$ci.ub[i])
      }
    }
  }
```
Im `return()`:
```r
    emm_flanker = emm$flanker[["est"]], emm_flanker_lb = emm$flanker[["lb"]], emm_flanker_ub = emm$flanker[["ub"]],
    emm_simon   = emm$simon[["est"]],   emm_simon_lb   = emm$simon[["lb"]],   emm_simon_ub   = emm$simon[["ub"]],
    emm_stroop  = emm$stroop[["est"]],  emm_stroop_lb  = emm$stroop[["lb"]],  emm_stroop_ub  = emm$stroop[["ub"]],
    qm_pvalue   = qm_pvalue
```
Die neuen `_lb`- und `_ub`-Variablen musst du auch im Hauptskript auslesen (`PEB_mainscript.R:332–335`) und in `extract_variables()` übernehmen (`PEB_mainscript.R:360–362`).
Nach der Umstellung auf `rma.mv()` (5.1) bleibt die Logik gleich: Dort ersetzt du `rma(...)` durch `rma.mv(yi_dz, vi_dz, mods = ..., random = ~ 1 | study_id / dataset_id, ...)`. Auch dort testet `QMp` alles außer dem Intercept.

### 5.3 🟠 KIs der EMMs fehlen
Laut Präregistrierung werden EMMs **mit 95 %-KI** berichtet und geplottet. Aktuell werden nur die Punktschätzer zurückgegeben. Das ist mit dem Code in 5.2 erledigt. Danach `generate_sca_plot.R` um Fehlerbalken pro Task erweitern.

### 5.4 🟠 Heterogenität pro Universe (deine Min/Max-Idee)
> ➡️ Ausführlich und erweitert in **Teil 5b**. Dieser Abschnitt bleibt nur zur Orientierung stehen.

Zusätzlich zurückgeben:
```r
k_datasets = nrow(study_data),
dz_min = min(study_data$yi_dz), dz_max = max(study_data$yi_dz),
sigma2_study = meta_overall$sigma2[1], sigma2_dataset = meta_overall$sigma2[2]
```
Min und Max sind anschaulich, hängen aber stark von k und einzelnen kleinen Datensätzen ab. Die Varianzkomponenten (σ²) bzw. ein Prädiktionsintervall (`predict(meta_overall)$pi.lb/pi.ub`) sind die methodisch bessere Antwort auf die Frage, ob eine Pipeline heterogenere Effekte erzeugt. Ich würde beides berichten und die Min/Max-Werte explorativ kennzeichnen.

### 5.5 🟠 Deskriptiva: Trial-Anzahl PE vs. Kontrolle
Laut Präregistrierung sollen die mittlere Anzahl der Post-Error- und der Kontroll-Trials berichtet werden. Aktuell gibt es nur `n_trials_final`, also beide Bedingungen zusammen. Ergänzen:
```r
trial_counts <- df_clean %>% count(unique_subject, Trial_Status) %>%
  group_by(Trial_Status) %>% summarise(m = mean(n))
n_pe_mean  <- trial_counts$m[trial_counts$Trial_Status == "post_error"]
n_con_mean <- trial_counts$m[trial_counts$Trial_Status == "control"]
```

### 5.6 🟡 dz und Varianz – passt
`yi = mean_diff / sd_diff` und `vi = 1/n + d²/(2n)` ist eine übliche Näherung. Die Filter für mindestens 2 Personen und SD > 0 setzen die Präregistrierung („< 2 subjects → Datensatz raus“) korrekt um.

---

## Teil 5b – Spannweite & Streuung der Effektstärken

Es gibt **zwei Ebenen**, die beide berichtet werden sollen. Dieser Abschnitt fasst 5.4 und Teile von 7.1 zusammen und ergänzt, was dort noch fehlt.

| Ebene | Frage | Datenbasis |
|---|---|---|
| **1 – innerhalb eines Universes** | Macht eine Pipeline die Effekte zwischen den Datensätzen heterogener? | dz der ~60 Datensätze einer Pipeline |
| **2 – über alle Universes** | Wie stark variiert der gepoolte Effekt je nach Analyseentscheidung? (Kernfrage der Präregistrierung) | gepoolte dz der 2560 (PES) bzw. 1280 (PEA) Pipelines |

### 5b.1 🟠 Ebene 1: Kennzahlen pro Universe in `run_meta_analysis()` zurückgeben
Nach der Haupt-Meta-Analyse (Schritt 3 in `run_meta_analysis.R`):
```r
pred <- predict(meta_overall)          # Prädiktionsintervall: wo liegt der Effekt eines NEUEN Datensatzes?

spread <- list(
  k_datasets     = nrow(study_data),
  dz_min         = min(study_data$yi_dz),
  dz_max         = max(study_data$yi_dz),
  dz_median      = median(study_data$yi_dz),
  dz_sd          = sd(study_data$yi_dz),
  dz_iqr         = IQR(study_data$yi_dz),
  sigma2_study   = meta_overall$sigma2[1],   # mit rma.mv (5.1); mit rma() stattdessen meta_overall$tau2
  sigma2_dataset = meta_overall$sigma2[2],
  pi_low         = pred$pi.lb,
  pi_high        = pred$pi.ub
)
return(c(list(d_value = d_value, ci_low = ci_low, ci_high = ci_high, …), spread,
         list(study_data = study_data)))     # study_data für 5b.2
```
- Wenn die Meta-Analyse fehlschlägt (`meta_overall` ist NULL), alle Werte auf NA setzen. Dasselbe gilt für `empty_meta()` (6.1). Dort `study_data = tibble()` mit 0 Zeilen zurückgeben.
- Im Multiverse (Block 6) jede Kennzahl als eigene Variable mit `_pes` / `_pea` anlegen, z. B. `dz_sd_pes <- pes$dz_sd`, und in `extract_variables()` aufnehmen. Durch das Long-Format (6.2) landen sie automatisch in `results_long`.
- **Interpretation:** Min und Max sind anschaulich, hängen aber stark von k und einzelnen kleinen Datensätzen ab. **σ² und das Prädiktionsintervall** sind die methodisch bessere Antwort auf die Frage nach der Heterogenität. Ich würde beides berichten und Min/Max als deskriptiv bzw. explorativ kennzeichnen.

### 5b.2 🟠 dz pro Datensatz für jedes Universe speichern (wichtigster Punkt)
Damit lassen sich **alle** Kennzahlen später nachträglich berechnen, ohne das Multiverse neu zu rechnen. Das gilt auch für die Roland-Auswertung nach Task und RSI (7.3).
```r
# im Multiverse (Block 6) – nur die nötigen Spalten, um Speicher zu sparen
dz_by_dataset_pes <- pes$study_data %>% select(study_id, dataset_id, task_name, n_subj, yi_dz, vi_dz)
dz_by_dataset_pea <- pea$study_data %>% select(any_of(c("study_id", "dataset_id", "task_name", "n_subj", "yi_dz", "vi_dz")))

# nach execute_multiverse()
dz_long <- extract_variables(M, dz_by_dataset_pes, dz_by_dataset_pea) %>%
  select(.universe, starts_with("node"), dz_by_dataset_pes, dz_by_dataset_pea) %>%
  pivot_longer(c(dz_by_dataset_pes, dz_by_dataset_pea),
               names_to = "outcome", names_prefix = "dz_by_dataset_", values_to = "dz_data") %>%
  unnest(dz_data)
write_csv(dz_long, "output/dz_by_dataset.csv")
```
Größe: etwa 3840 Universes × 60 Datensätze ≈ 230.000 Zeilen. Das ist unproblematisch.
✅ Geprüft (01.12., multiverse 0.6.2): `extract_variables()` übernimmt Tibbles als Listen-Spalte, und `unnest()` funktioniert wie oben.

### 5b.3 🟠 Ebene 2: Streuung über alle Universes in `effect_size_extraction()`
Eine Hilfsfunktion, die für jede Gruppierung dieselben Kennzahlen liefert (global, pro Kombination aus Node 6 und 7 aus 7.1, konservativ aus 7.2):
```r
summarise_spread <- function(d) {
  d %>% summarise(
    n_universes    = sum(!is.na(d_value)),
    mean_d         = mean(d_value, na.rm = TRUE),
    median_d       = median(d_value, na.rm = TRUE),
    sd_d           = sd(d_value, na.rm = TRUE),
    iqr_d          = IQR(d_value, na.rm = TRUE),
    q05            = quantile(d_value, .05, na.rm = TRUE),
    q95            = quantile(d_value, .95, na.rm = TRUE),
    min_d          = min(d_value, na.rm = TRUE),
    max_d          = max(d_value, na.rm = TRUE),
    prop_ci_incl_0 = mean(ci_low <= 0 & ci_high >= 0, na.rm = TRUE),   # Anteil "nicht signifikant"
    prop_sig_pos   = mean(ci_low > 0,  na.rm = TRUE),
    prop_sig_neg   = mean(ci_high < 0, na.rm = TRUE),
    .groups = "drop")
}

global        <- results_long %>% group_by(outcome) %>% summarise_spread()
marginalized  <- results_long %>% group_by(outcome, n6_eligibility, n7_trial_def) %>% summarise_spread()  # = 7.1
```

**Welche Entscheidung zählt am meisten?** Spannweite pro Node:
```r
node_cols <- grep("^n[1-8]_", names(results_long), value = TRUE)

node_impact <- purrr::map_dfr(node_cols, function(n) {
  results_long %>%
    group_by(outcome, option = .data[[n]]) %>%
    summarise(median_d = median(d_value, na.rm = TRUE), .groups = "drop") %>%
    mutate(node = n)
}) %>%
  group_by(outcome, node) %>%
  summarise(range_of_medians = max(median_d) - min(median_d), .groups = "drop") %>%
  arrange(outcome, desc(range_of_medians))
```
*Optional, aber genauer:* Bei Nodes mit zwei Optionen werden Paare von Universes gebildet, die sich **nur** in diesem Node unterscheiden. Dann wird die Verteilung der Differenzen berichtet, z. B. „log statt none verändert dz im Median um …“.

**Führt die Pipeline zu heterogeneren Effekten?** Das verbindet Ebene 1 mit Ebene 2:
```r
heterogeneity_by_node <- purrr::map_dfr(node_cols, function(n) {
  results_long %>%
    group_by(outcome, option = .data[[n]]) %>%
    summarise(median_dz_sd = median(dz_sd, na.rm = TRUE),
              median_dz_range = median(dz_max - dz_min, na.rm = TRUE),
              median_sigma2 = median(sigma2_study + sigma2_dataset, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(node = n)
})
```

- Die Funktion soll ihre Ergebnisse **zurückgeben** (`return(list(global = …, marginalized = …, conservative = …, node_impact = …, heterogeneity_by_node = …))`) statt nur `print()`, damit die Zahlen fürs Manuskript als Objekte vorliegen. Am besten zusätzlich als CSV in `output/` speichern.

### 5b.4 Checkliste Spannweite
- [ ] `run_meta_analysis()`: Kennzahlen aus 5b.1 und `study_data` zurückgeben, NA-Fälle abfangen.
- [ ] `empty_meta()`: dieselben Felder mit NA und `study_data = tibble()`.
- [ ] Multiverse Block 6: Variablen mit `_pes` / `_pea` und `dz_by_dataset_*` anlegen und in `extract_variables()` aufnehmen.
- [ ] `dz_long` bauen und speichern (5b.2). Vorher die Übernahme der Listen-Spalte testen.
- [ ] `summarise_spread()`, `node_impact` und `heterogeneity_by_node` in `effect_size_extraction()` (5b.3), jeweils für PES und PEA.
- [ ] Im Paper festlegen, welche Kennzahlen in den Haupttext kommen. Vorschlag: Median, IQR, Min–Max, Anteil der KIs, die 0 einschließen, und die Node-Rangfolge. Der Rest kommt in den Anhang.

---

## Teil 6 – PEA (Todo 9)

PEA fehlt bisher komplett. Plan (Stand 01.12.): **ein Multiverse, zwei Outcomes**, Ergebnisse im **Long-Format**, **eine** Plot-Funktion für beide SCPs, der **2D-Plot** als Kombination.

### 6.1 🟠 Berechnung: PES und PEA im selben Universe
Das Preprocessing ist identisch (Nodes 1–5, 8, Trial-Definition, Matching). Ein zweites Multiverse würde alles doppelt rechnen. Deshalb am Ende jedes Universes zwei Meta-Analysen:
```r
# run_meta_analysis() bekommt ein Argument für die abhängige Variable
run_meta_analysis <- function(df_clean, dv) {   # dv = "target_rt" oder "accuracy"
  subj <- df_clean %>%
    group_by(study_id, dataset_id, task_name, unique_subject, Trial_Status) %>%
    summarise(m = mean(.data[[dv]], na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = Trial_Status, values_from = m)
  ...   # Rest wie bisher (dz, Meta-Analyse, Meta-Regression)
}

# gleiche Liste wie run_meta_analysis(), nur mit NA (für nicht präregistrierte PEA-Universes)
empty_meta <- function() {
  list(d_value = NA, ci_low = NA, ci_high = NA,
       emm_flanker = NA, emm_flanker_lb = NA, emm_flanker_ub = NA,
       emm_simon   = NA, emm_simon_lb   = NA, emm_simon_ub   = NA,
       emm_stroop  = NA, emm_stroop_lb  = NA, emm_stroop_ub  = NA,
       qm_pvalue = NA)          # bei Erweiterungen (k, sigma2, Trial-Anzahlen …) mitpflegen!
}

# im Multiverse (Block 6)
pes <- run_meta_analysis(df_clean, dv = "target_rt")                      # siehe 2.2
pea <- if (pea_allowed) run_meta_analysis(df_clean, dv = "accuracy") else empty_meta()

d_value_pes <- pes$d_value;  ci_low_pes <- pes$ci_low;  ci_high_pes <- pes$ci_high
d_value_pea <- pea$d_value;  ci_low_pea <- pea$ci_low;  ci_high_pea <- pea$ci_high
# genauso für EMMs, qm_pvalue, k_datasets … -> immer mit Endung _pes / _pea
```

**`pea_allowed`:** Laut Präregistrierung gibt es Node 6 „nur korrekte Trials“ und „CCEC“ nur für PES. Am saubersten zusammen mit der Umstellung aus 3.7, bei der der Branch nur den Namen der Option zurückgibt:
```r
restriction <- branch(n6_eligibility,
                      "none" ~ "none", "correct" ~ "correct",
                      "cex" ~ "cex", "ccec" ~ "ccec")
pea_allowed <- restriction %in% c("none", "cex")
```
→ Ergebnis: **2560 PES-Werte und 1280 PEA-Werte**, die übrigen PEA-Werte sind NA. Das entspricht genau der Präregistrierung.

**Bei PEA festlegen bzw. prüfen:**
- ❓ **Vorzeichen:** `post_error - control` ist bei PEA meist **negativ**, weil die Accuracy nach Fehlern sinkt. Das in Achsenbeschriftung und Text klar benennen, z. B. „negative Werte = schlechtere Accuracy nach Fehlern“.
- **Node 2 wirkt bei PEA nur indirekt:** Die Accuracy wird nicht transformiert. „none“ und „log“ unterscheiden sich bei PEA nur über die Ausreißer-Entfernung in Node 3. Das ist präregistriert, sollte beim Lesen des SCP aber bekannt sein.
- **Deckeneffekte:** Bei einer Kontroll-Accuracy von fast 100 % ist `sd_diff` klein, und dz kann sehr groß werden. Die Verteilung der dz-Werte pro Datensatz einmal ansehen.

### 6.2 🟠 Ergebnisse im Long-Format (Spalte `outcome`)
Nach `extract_variables()` (alle `_pes`- und `_pea`-Variablen übergeben) einmal umformen. Dann ist jede Zeile ein Universe × Outcome:
```r
results_long <- final_results_clean %>%
  pivot_longer(
    cols = matches("_(pes|pea)$"),
    names_to = c(".value", "outcome"),
    names_pattern = "(.*)_(pes|pea)$"
  ) %>%
  filter(!(outcome == "pea" & is.na(d_value)))   # nicht präregistrierte PEA-Universes raus
write_csv(results_long, "output/results_long.csv")
```
**Vorteil:** Alle Auswertungsfunktionen bekommen einfach `outcome` als Filter, du brauchst keinen zweiten Satz Funktionen. Das gilt für `effect_size_extraction()`, die Summaries (A, 7.1), die konservative Pipeline (B, 7.2), den Task-Plot und den Roland-Plot:
```r
effect_size_extraction(results_long %>% filter(outcome == "pes"))
effect_size_extraction(results_long %>% filter(outcome == "pea"))
```
⚠️ Wenn ein Universe für PEA ausfällt, obwohl PEA erlaubt ist (z. B. zu wenige Datensätze), ist `d_value` ebenfalls NA und wird durch den Filter oben mit entfernt. Vor dem Filter einmal zählen: `sum(is.na(final_results_clean$d_value_pea) & <PEA erlaubt>)` sollte 0 sein, sonst diese Universes berichten.

### 6.3 🟠 Darstellung

**a) Ein eigener SCP für jeden Outcome (Hauptteil)**
Aus `generate_sca_plot_main()` und `generate_sca_plot()` **eine** Funktion machen, mit Argumenten statt kopiertem Code:
```r
generate_sca_plot <- function(results_long, outcome, show_tasks = FALSE, y_label = "dz") { ... }

p_pes <- generate_sca_plot(results_long, outcome = "pes", y_label = "PES (dz)")
p_pea <- generate_sca_plot(results_long, outcome = "pea", y_label = "PEA (dz)")
# explorativ (Anhang): show_tasks = TRUE -> EMMs + KIs pro Task farbig
```
- Jeder SCP wird nach seinem **eigenen** Effekt sortiert (klassisch nach Simonsohn).
- Für die Vergleichbarkeit: **gleiche Reihenfolge der Nodes, gleiche Labels, gleiche Farben** in beiden Plots.
- Im PEA-Dashboard hat Node 6 nur 2 Optionen. Das ist in Ordnung und zeigt direkt, dass die anderen Optionen für PEA nicht vorgesehen sind.

**b) Kombination – drei Varianten:**

| Variante | Was man sieht | Bewertung |
|---|---|---|
| **2D-Plot PES × PEA** (ein Punkt pro Pipeline, gefärbt z. B. nach Node 7) | Erzeugen Pipelines mit großem PES auch großen bzw. negativen PEA? Gibt es Cluster? | ⭐ **präregistriert**, muss rein. Das ist die eigentliche Kombination. |
| **Gekoppelter SCP**: oben PES, darunter PEA **derselben** Pipelines an derselben x-Position, unten **ein** gemeinsames Dashboard | Ob PEA mit PES „mitläuft“, direkt entlang der Spezifikationen | Nur für die 1280 gemeinsamen Pipelines (Node 6 = none / CEX). PEA ist nicht nach PEA sortiert und wirkt „zackig“. → **Anhang** |
| Beide SCPs nebeneinander (`p_pes \| p_pea`) | direkter Größenvergleich | Zwei Sortierungen nebeneinander verwirren schnell, bei 2560 Pipelines wird es eng. → eher nicht |

```r
# gemeinsame Pipelines (Basis für 2D-Plot und gekoppelten SCP)
shared <- final_results_clean %>%
  filter(!is.na(d_value_pea)) %>%
  arrange(d_value_pes) %>%
  mutate(spec_rank = row_number())

# 2D-Plot (präregistriert)
p_2d <- ggplot(shared, aes(d_value_pes, d_value_pea, colour = n7_trial_def)) +
  geom_hline(yintercept = 0) + geom_vline(xintercept = 0) +
  geom_point(alpha = .5) +
  labs(x = "PES (dz)", y = "PEA (dz)", colour = "Trial-Definition")

# gekoppelter SCP (Anhang)
p_top <- ggplot(shared, aes(spec_rank, d_value_pes)) +
  geom_errorbar(aes(ymin = ci_low_pes, ymax = ci_high_pes), alpha = .3) + geom_point(size = .6)
p_mid <- ggplot(shared, aes(spec_rank, d_value_pea)) +
  geom_errorbar(aes(ymin = ci_low_pea, ymax = ci_high_pea), alpha = .3) + geom_point(size = .6)
# + gemeinsames Dashboard wie bisher -> p_top / p_mid / p_dashboard
```

**Empfehlung:**
- **Hauptteil:** SCP PES, SCP PEA und der 2D-Plot.
- **Anhang:** der gekoppelte SCP und die explorativen Task-SCPs (passt zu Todo 12).

### 6.4 Checkliste PEA (Reihenfolge)
- [ ] `run_meta_analysis()` um `dv` erweitern und `empty_meta()` schreiben. Danach mit einem einzelnen, von Hand erzeugten `df_clean` testen.
- [ ] `restriction` / `pea_allowed` einbauen, am besten zusammen mit der Umstellung aus 3.7.
- [ ] Die Variablen mit `_pes` / `_pea` im Multiverse (Block 6) und in `extract_variables()` ergänzen.
- [ ] `results_long` bauen (6.2) und die Auswertungsfunktionen mit `outcome` aufrufen. Das betrifft auch 7.1, 7.2 und 7.3.
- [ ] Eine einheitliche `generate_sca_plot()` (6.3a), dann den 2D-Plot und zum Schluss den gekoppelten SCP.
- [ ] **Probelauf** mit der „NUR ZUM TESTEN“-Zeile auf 2–3 Datensätzen: Ist PEA genau dort NA, wo Node 6 = „nur korrekte Trials“ oder CCEC ist?
- [ ] Vorzeichen von PEA festlegen und in allen Plots und Texten einheitlich benennen.

---

## Teil 7 – Auswertung & Outputs

### 7.1 🟠 (A) Über das Preprocessing gemittelte Summaries (Todo 8)
> ➡️ Wird mit `summarise_spread()` aus **5b.3** umgesetzt, `group_by(outcome, n6_eligibility, n7_trial_def)`. Die Skizze unten ist damit überholt.

Laut Präregistrierung **pro Kombination aus Node 6 und Node 7**. Aktuell wird nur nach Node 7 gruppiert (`effect_size_extraction.R:28`).
```r
marginalized <- final_results_clean %>%
  group_by(n6_eligibility, n7_trial_def) %>%
  summarise(n_universes = sum(!is.na(d_value)),
            mean_d = mean(d_value, na.rm = TRUE), median_d = median(d_value, na.rm = TRUE),
            q25 = quantile(d_value, .25, na.rm = TRUE), q75 = quantile(d_value, .75, na.rm = TRUE),
            min_d = min(d_value, na.rm = TRUE), max_d = max(d_value, na.rm = TRUE), .groups = "drop")
```

### 7.2 🟠 (B) Konservative Referenz-Pipeline (Todo 6)
Fehlt bisher. Laut Präregistrierung gelten für die Nodes 1, 2, 3, 4, 5, 8 die Optionen 1, 1, 2, 4, 2, 2:
```r
conservative <- results_long %>%                    # Namen nach Konvention 9.1
  filter(n1_trial_bounds == "yes", n2_transform == "none",
         n3_within_outlier == "sd_3", n4_subj_acc == "both",
         n5_subj_rt == "sd_3", n8_min_pe == "min_10")
# → 20 Universes (PES: 4 × 5) bzw. 10 (PEA), je mit dz + KI berichten
conservative %>% group_by(outcome, n6_eligibility, n7_trial_def) %>% summarise_spread()   # 5b.3
```

### 7.3 🟡 Roland: Streuung nach Task-Typ und RSI (Todo 10)
`RSI_ms` steht in `data/ACDC_dataset_info.xlsx` (numerisch), aber nur für 19 von 64 DS, der Rest ist NA. (In der alten Datei stand dort der Text „NA“, R hat die Spalte deshalb als Text gelesen. In der neuen Datei ist das behoben.) Für DS 56–64 gibt es ein zufälliges ITI (400–1000 ms), für DS 50/51 ein abweichendes RSI nach Fehlern.
❓ Vor der Grafik klären, wie mit fehlenden oder variablen RSIs umgegangen wird: als eigene Kategorie „unbekannt / variabel“ oder als Mittelwert.
Technisch: `run_meta_analysis()` gibt zusätzlich `study_data` zurück, also die dz pro Datensatz. Dann lässt sich Range bzw. IQR pro Task und RSI-Kategorie berechnen, ohne das Multiverse neu zu rechnen. Vorsicht beim Speicherbedarf: 2560 × 64 Zeilen sind aber unproblematisch.

### 7.4 🟡 Kleinere Fehler in `effect_size_extraction.R`
- Zeile 57: Die Überschrift sagt „(Node 1)“, gemeint ist Node 8.
- Zeile 58: Die Variable `bounds_stats` wird überschrieben. Funktioniert, ist aber verwirrend.
- Die Funktion gibt nichts zurück (nur `print`). Besser `return(list(global = ..., marginalized = ..., conservative = ...))`, damit die Zahlen fürs Manuskript als Objekte vorliegen.

### 7.5 🟡 Plots (Todo 11 – erst ganz am Ende)
- Node-Namen und Option-Labels anpassen (nach 2.1 und 3.7).
- EMM-Fehlerbalken ergänzen (5.3).
- Den Rest nach Krähmer erst überarbeiten, wenn die Zahlen feststehen.

---

## Teil 8 – Aufräumen

- 🔴 **`sample_description.R`:** `weighted.mean(mean_age, n_participants)` läuft über **Trial-Zeilen**. Jeder Datensatz wird dadurch mit Trial-Anzahl × Teilnehmerzahl gewichtet. **Erst auf Datensatz-Ebene verdichten** (`distinct(dataset_id, mean_age, percentage_female, n_participants)`), dann gewichten. Außerdem fragt das Skript die DB ein zweites Mal komplett ab: Die Angaben stehen in `dataset_table`, eine kleine Abfrage reicht.
- 🟡 **Pakete:** `dplyr`, `tidyr`, `readr`, `ggplot2` sind schon in `tidyverse` enthalten. `lme4` wird nicht benutzt. `library(tidyverse)` steht in Zeile 410 doppelt. Zur Sicherheit `dplyr::lag()` bzw. `dplyr::lead()` explizit schreiben, weil `stats::lag()` etwas völlig anderes macht.
- 🟡 **Git:** `.RData`, `.Rhistory` und `.Rproj.user/` sind versioniert. In `.gitignore` aufnehmen und mit `git rm --cached` aus dem Repo nehmen. Ergebnis-CSV und PNGs am besten in einen Ordner `output/`.
- 🟡 **README** ist noch auf die BA ausgerichtet (`BA_code.R`, `BA_code.Rproj`, PES-only). Am Ende aktualisieren, inklusive DB-Version.
- 🟡 **Rechenzeit:** Jedes Universe kopiert den kompletten Datensatz. Vor dem Volllauf `plan(multisession)` aktivieren und mit 2–3 Datensätzen testen (die Zeile „NUR ZUM TESTEN“ ist dafür gut). Zwischenergebnisse regelmäßig sichern.

---

## Teil 9 – Ergänzungen aus dem Gesamt-Check (01.12.)

Diese Punkte fehlten noch oder ergeben sich erst aus dem Zusammenspiel der anderen Teile.

### 9.1 🟠 Einheitliche Namen festlegen – **vor allen anderen Änderungen**
Die Code-Stücke in dieser Datei verwenden gemischte Namen (`node7_restrictions`, `n6_eligibility`, `node8_trial_def` …), weil sie zu verschiedenen Zeitpunkten entstanden sind. Wer sie so übernimmt, erzeugt Fehler. Deshalb einmal die endgültigen Namen festlegen und **alle** Code-Stücke beim Übernehmen darauf anpassen. Vorschlag:

| Präregistrierung | Branch-Name | Optionen |
|---|---|---|
| Node 1 | `n1_trial_bounds` | `"yes"`, `"no"` |
| Node 2 | `n2_transform` | `"none"`, `"log"` |
| Node 3 | `n3_within_outlier` | `"no"`, `"sd_3"` |
| Node 4 | `n4_subj_acc` | `"no"`, `"chance"`, `"sd_3"`, `"both"` |
| Node 5 | `n5_subj_rt` | `"none"`, `"sd_3"` |
| Node 6 | `n6_eligibility` | `"none"`, `"correct"`, `"cex"`, `"ccec"` |
| Node 7 | `n7_trial_def` | `"classic"`, `"robust"`, `"extended_e2"`, `"extended_e3"`, `"matching"` |
| Node 8 | `n8_min_pe` | `"none"`, `"min_10"` |

Betroffen: `PEB_mainscript.R` (Branches, `pea_allowed`), `effect_size_extraction.R`, `generate_sca_plot*.R` (`node_order`, `node_names`, `choice_names`), `generate_task_plot.R` sowie die Filter für die konservative Pipeline (7.2) und `node_cols` (5b.3).

✅ **Stand 01.12.:** Alle Code-Stücke (` ```r `-Blöcke) in dieser Datei verwenden jetzt diese Namen und Optionen. Text und Tabellen, die den **aktuellen** Code beschreiben (z. B. 2.1, 7.4), nennen bewusst noch die alten Namen, damit du die Stellen im Skript findest.

### 9.2 🟠 Plot-Labels nachziehen
`generate_sca_plot.R` und `generate_sca_plot_main.R` übersetzen Optionsnamen in Beschriftungen, z. B. `"below_50" = "< 50%"` und `"both" = "± 3 SD & <50%"`. Nach 1.5 / 2.6 (Rategrenze) und 9.1 stimmen diese Labels nicht mehr. Neue Labels z. B. `"chance" = "≤ chance"` und `"both" = "± 3 SD & ≤ chance"`. Bei unbekannten Namen zeigt `recode()` sonst einfach den Rohnamen an, ohne Fehlermeldung.

### 9.3 🔴 Rategrenze: fehlende Werte werfen ganze Datensätze still raus
Für DS 4 steht im Excel „?“. `as.numeric("?")` ergibt `NA`. Dann ist `subj_acc > chance` NA, und `filter()` entfernt **alle Personen von DS 4**, ohne Warnung. Dasselbe passiert mit jedem neuen Datensatz aus der Oktober-Version, der im Excel noch fehlt.
✅ **Stand 01.12.:** Es gibt jetzt die bereinigte Datei `data/ACDC_dataset_info.xlsx`. Darin sind alle Spalten numerisch, fehlende Werte sind leere Zellen und werden in R zu `NA`, und es gibt keine Bemerkungen mehr. Die alte `RSI_responseopt_ACDC.xlsx` ist unverändert und kann archiviert werden.
```r
chance_levels <- readxl::read_excel("data/ACDC_dataset_info.xlsx") %>%
  transmute(dataset_id, chance = 1 / num_response_options)      # DS 4 -> NA

# Prüfen: jeder Datensatz hat eine Rategrenze?
missing_chance <- setdiff(unique(raw_data$dataset_id),
                          chance_levels$dataset_id[!is.na(chance_levels$chance)])
if (length(missing_chance) > 0) warning("Keine Rategrenze für DS: ", paste(missing_chance, collapse = ", "))

# Fallback (bewusst entscheiden und dokumentieren, siehe 1.5)
chance_levels <- chance_levels %>% mutate(chance = coalesce(chance, 0.5))
```

### 9.4 🔴 Konkrete Lösung für 3.2 in der bestehenden Struktur
3.2 beschreibt das Problem, eine Lösung gab es bisher nur in der (veralteten) Skizze 3.7. Wenn du die Struktur mit den `elig_*`-Spalten **behältst**, geht es so: direkt nach Block 2 eine Gültigkeits-Spalte und ihre Nachbarn berechnen und in Block 4 mitprüfen.
```r
df_flags <- df_flags %>%
  group_by(unique_subject, block) %>%
  mutate(
    ok       = coalesce(rt_eligible & subj_eligible & !is.na(accuracy), FALSE),
    ok_lag1  = lag(ok, 1, default = FALSE),
    ok_lead1 = lead(ok, 1, default = FALSE), ok_lead2 = lead(ok, 2, default = FALSE), ok_lead3 = lead(ok, 3, default = FALSE),
    ok_lag2  = lag(ok, 2, default = FALSE),  ok_lag3  = lag(ok, 3, default = FALSE)
  ) %>% ungroup()

# Block 4, Beispiel classic: Fehler (E) bzw. Vorgänger (C) müssen selbst gültig sein
Trial_Status = case_when(
  acc_lag1 == 0 & ok_lag1 & elig_e1      ~ "post_error",
  acc_lag1 == 1 & ok_lag1 & elig_classic ~ "control",
  TRUE ~ NA_character_)
# robust:      Kontrolle  acc_lead1 == 0 & ok_lead1
# extended_e2: Kontrolle  (acc_lead2 == 0 & ok_lead2) bzw. (acc_lag2 == 0 & ok_lag2)   – analog e3
```
Der Ziel-Trial selbst wird weiterhin im finalen Filter (Block 5) geprüft. Den Filter dort am besten auf `ok` umstellen: `filter(!is.na(Trial_Status), ok)`. Das deckt `rt_eligible`, `subj_eligible` und Non-Responses (1.2) auf einmal ab.

### 9.5 🟠 Abhängigkeit: Matching braucht `elig_e1` und `elig_classic`
`match_trials_hajcak.R` liest die Spalten `elig_e1` und `elig_classic` aus Block 3. Wenn du Node 6 nach 3.7 umbaust und diese Spalten wegfallen, bricht das Matching. Entweder die beiden Spalten im Umbau weiter erzeugen, oder die Funktion anpassen (dann Bescheid geben).
❓ **Entscheidung:** Umbau nach 3.7 (Funktion `define_trials()`) oder bestehende Struktur mit 9.4 behalten? Wenn die Entscheidungen zu 3.1, 3.3, 3.4 und 3.6 wenig ändern, ist **behalten + 9.4** der kleinere und sicherere Schritt.

### 9.6 🟡 Plausibilitäts-Checks einbauen
```r
nrow(expand(M))                                   # muss 2560 sein (2·2·2·4·2·4·5·2)
# nach dem Lauf:
sum(!is.na(final_results_clean$d_value_pes))      # 2560 (sonst: welche Universes sind ausgefallen?)
sum(!is.na(final_results_clean$d_value_pea))      # 1280
```

### 9.7 🟡 Personenzahl genauer zählen
`n_subjects_final` zählt alle Personen in `df_clean`. Darunter sind auch Personen, die keinen Post-Error- oder Kontroll-Trial haben und daher gar nicht in dz eingehen. Besser zählt `run_meta_analysis()` die Personen, die tatsächlich in dz eingehen (`n_subj_total = nrow(subj_data)`), getrennt für PES und PEA. Für 5.5 die Trial-Anzahlen über `extract_variables()` mit ausgeben.

### 9.8 ❓ Explorative Task-Analyse auch für PEA?
Die Präregistrierung formuliert die explorative Moderatoranalyse nur für **PES** („whether … the PES effect systematically vary across task types“). Die Funktion liefert die EMMs aber automatisch auch für PEA. Entscheiden: nur PES berichten, so wie präregistriert, oder PEA zusätzlich als explorative Erweiterung kennzeichnen.

### 9.9 🟡 Parallelisierung greift aktuell nicht
`plan(multisession)` allein reicht nicht. `execute_multiverse()` (Version 0.6.2) braucht zusätzlich `parallel = TRUE`:
```r
plan(multisession, workers = parallel::detectCores() - 1)
execute_multiverse(M, parallel = TRUE, progress = TRUE)
```
Funktionen, die mit `source()` geladen werden (z. B. `match_trials_hajcak`), müssen in den Worker-Prozessen verfügbar sein. Bei Fehlern wie „could not find function“ zuerst hier suchen.

### 9.10 🟡 Reproduzierbarkeit & Ordner
- `dir.create("output", showWarnings = FALSE)` am Anfang, weil mehrere Code-Stücke in `output/` schreiben.
- Am Ende `writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")` oder `renv::snapshot()`, damit Paketversionen (metafor, multiverse, clue …) fürs Paper dokumentiert sind.

### 9.11 🟡 Trial-Definition testen – auch ohne Umbau
Der Mini-Sequenz-Test aus 3.7 gilt für jede Variante. Vor dem ersten Volllauf Block 3+4 einmal auf einer handgebauten Sequenz laufen lassen, z. B. `C C E C C E E C C | C E C` mit Blockgrenze und einem ungültigen Fehler, für alle Kombinationen aus Node 6 und Node 7. Das Ergebnis mit der Erwartung auf Papier vergleichen. Das Testskript für das Matching (Scratchpad, `test_matching.R`) kann als Vorlage dienen.

---

## Empfohlene Reihenfolge

0. **Offene Entscheidungen zu Teil 3 klären** (3.1, 3.4, 3.6, 9.5). Sie bestimmen, wie Block 3/4 aussieht. Alles andere kann schon vorher umgesetzt werden.
1. **Teil 0** – Skript wieder lauffähig machen (5 Minuten)
2. **9.1** – endgültige Namen festlegen und Branches umbenennen
3. **Teil 1 + 9.3** – Missing-Codes / Non-Responder, Rategrenzen (inkl. Fallback und Check), Task-Typen
4. **Teil 2** – Nodes 4/5 pro Datensatz und sequenziell, Node 2 in die Effektstärke
5. **Teil 3 + 9.4 / 9.5 + 9.11** – Trial-Definition inkl. Gültigkeit der Nachbarn, mit Mini-Sequenz testen
6. **Teil 4** – neues Matching im Hauptskript einbinden
7. **Teil 5 + 5b + 9.7** – `rma.mv` mit Studienebene, QM-Fix, EMM-KIs, Trial-Anzahlen, Kennzahlen zur Spannweite, dz pro Datensatz
8. **Teil 6** – PEA im selben Lauf
9. **9.6 / 9.9 / 9.10** – Checks, Parallelisierung, Ordner; dann Probelauf mit 2–3 Datensätzen, danach Volllauf
10. **Teil 7 + 9.2** – Summaries (A), (B), 2D-Plot, Roland, Plot-Labels
11. **Teil 8** und Plots / Manuskript (Todos 11–13). **Finaler Lauf mit der DB-Version vom 1.10.2026 (1.1).**

## Offene Entscheidungen (❓) auf einen Blick

| # | Frage | Mein Vorschlag |
|---|---|---|
| ~~1.2~~ | ~~Non-Responder-Definition~~ | ✅ geklärt: RT = NA → Accuracy = NA (+ Obergrenze für RT) |
| 1.2 | `rt <= 0` in DS 2/3 = Auslasser? | optional, fürs Paper im Codebook prüfen |
| ~~1.3~~ | ~~DS 17~~ | ✅ geklärt: kein Problem |
| 3.1 | Extended: Kontrolle gepoolt oder gleich gewichtetes Mittel aus E−n und E+n? | festlegen + als Abweichung von der Präregistrierung dokumentieren |
| ~~3.3~~ | ~~Zusätzliche CEX-Bedingung für Kontrolle gewollt?~~ | ✅ entschieden: CX-Sequenz (Code passt, Abweichung dokumentieren) |
| 1.5 | Rategrenze für DS 4 und DS 14 | klären, sonst 50 % als Fallback |
| 1.6 | „other“ / „negative priming“ in der Moderatoranalyse | Hauptanalyse: drin · Moderator: raus |
| ~~2.2~~ | ~~dz auf transformierten RTs berechnen?~~ | ✅ entschieden: log-Zweig durchgängig auf `target_rt` (Node 3, Matching, dz) |
| 2.6 | Node 4 „both“ sequenziell? | ja |
| 3.4 | CCEC für robust / extended | robust: CCEC inkl. Folge-C · extended: festlegen |
| 3.6 | Robust gepaart? | ja |
| 4.1 | Matching Code 1 oder Code 2 | Code 2 (LSAP) übernommen → als Abweichung von der Präregistrierung dokumentieren |
| 4.2 | Darf der PE-Trial selbst als Kandidat C dienen? | festlegen (aktuell: ja, wie im Original) |
| 5.1 | Studienebene = `study_id` oder `publication_id`? | `study_id` |
| 7.3 | Fehlende oder variable RSIs | eigene Kategorie |
| 6.1 | Vorzeichen bzw. Benennung von PEA (negativ = schlechtere Accuracy nach Fehlern) | so lassen, in Plots und Text klar benennen |
| 6.3 | Kombinierte Darstellung PES + PEA | Hauptteil: 2 SCPs + 2D-Plot · Anhang: gekoppelter SCP |
| 9.1 | Endgültige Branch- und Optionsnamen | Vorschlag aus der Tabelle in 9.1 |
| 9.5 | Node 6/7 umbauen (3.7) oder Struktur behalten (9.4)? | behalten + 9.4 |
| 9.8 | Explorative Task-Analyse auch für PEA? | nur PES im Hauptteil (präregistriert), PEA höchstens im Anhang |

**Blockiert den Start?** Nur die Entscheidungen zu **3.1, 3.4, 3.6 und 9.5** betreffen Block 3/4. Teil 0, 9.1, Teil 1 und Teil 2 kannst du sofort umsetzen. Die übrigen Entscheidungen werden erst später relevant.
