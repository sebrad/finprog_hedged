# Step 6 Memory Analysis: Ungenutzter RAM

## Problem: Keine Memory Cleanup!

**Aktuell**: Alle Zwischenobjekte bleiben im RAM bis Script-Ende

## Große Objekte & Wann sie entfernt werden können:

### Phase 1: Download (Zeile 117-126)
```r
raw_data <- download_yahoo(...)  # ~15 MB (11 symbols × 1285 dates)
```
**Kann entfernt werden nach**: Zeile ~350 (nachdem data_total erstellt)
**Einsparung**: ~15 MB

---

### Phase 2: Hedged Use Case (Zeile 146-280)

**1. data_hedged (Zeile 146-159)**
```r
data_hedged <- calc_log_returns(raw_data)
data_hedged <- hedge_returns(...)
data_hedged <- compute_all_features(...)  # ~50 MB
```
**Kann entfernt werden nach**: Zeile 214 (nach volatility model)
**Einsparung**: ~50 MB

**2. data_hedged_returns (Zeile 172)**
```r
data_hedged_returns <- calc_forward_targets(data_hedged, ...)  # ~50 MB
```
**Kann entfernt werden nach**: Zeile 189 (nach returns model trained)
**Einsparung**: ~50 MB

**3. data_hedged_vol (Zeile 197)**
```r
data_hedged_vol <- calc_forward_volatility(data_hedged, ...)  # ~50 MB
```
**Kann entfernt werden nach**: Zeile 214 (nach volatility model trained)
**Einsparung**: ~50 MB

**4. data_for_pairs_hedged (Zeile 221-232)**
```r
data_for_pairs_hedged <- calc_log_returns(raw_data)
data_for_pairs_hedged <- hedge_returns(...)
data_for_pairs_hedged <- compute_all_features(...)  # ~50 MB
```
**Kann entfernt werden nach**: Zeile 247 (nach pairwise created)
**Einsparung**: ~50 MB

**5. pairwise_hedged (Zeile 238-262)**
```r
pairwise_hedged <- create_pairwise_data_chunked(...)  # ~170 MB (90 pairs)
pairwise_hedged <- calc_forward_correlation_fast(...)
pairwise_hedged <- create_cross_features(...)
```
**Kann entfernt werden nach**: Zeile 280 (nach correlation model trained)
**Einsparung**: ~170 MB

---

### Phase 3: Total Use Case (Zeile 345-455)

**6. data_total (Zeile 345-362)**
```r
data_total <- calc_log_returns(raw_data)
data_total <- compute_all_features(...)  # ~55 MB (11 symbols incl. index)
```
**Kann entfernt werden nach**: Zeile ~400 (nach volatility model)
**Einsparung**: ~55 MB

**7. data_total_returns (Zeile ~350)**
```r
data_total_returns <- calc_forward_targets(data_total, ...)  # ~55 MB
```
**Kann entfernt werden nach**: Nach returns model trained
**Einsparung**: ~55 MB

**8. data_total_vol (Zeile ~380)**
```r
data_total_vol <- calc_forward_volatility(data_total, ...)  # ~55 MB
```
**Kann entfernt werden nach**: Nach volatility model trained
**Einsparung**: ~55 MB

**9. data_for_pairs_total (Zeile ~410)**
```r
data_for_pairs_total <- calc_log_returns(raw_data)
data_for_pairs_total <- compute_all_features(...)  # ~55 MB
```
**Kann entfernt werden nach**: Nach pairwise created
**Einsparung**: ~55 MB

**10. pairwise_total (Zeile ~440)**
```r
pairwise_total <- create_pairwise_data_chunked(...)  # ~190 MB (110 pairs)
```
**Kann entfernt werden nach**: Nach correlation model trained
**Einsparung**: ~190 MB

---

## Gesamtpotenzial:

| Phase | Objekte | Aktuell | Mit Cleanup | Einsparung |
|-------|---------|---------|-------------|------------|
| **Hedged** | 5 große Objekte | ~370 MB | ~0 MB | **370 MB** |
| **Total** | 5 große Objekte | ~410 MB | ~0 MB | **410 MB** |
| **raw_data** | 1 Objekt | ~15 MB | ~0 MB | **15 MB** |
| **TOTAL** | **11 Objekte** | **~795 MB** | **~0 MB** | **~795 MB** 🔥 |

---

## Optimierungsstrategie:

### Strategie A: Aggressive Cleanup (Empfohlen)
Nach jedem Trainingsschritt:
```r
# Nach Returns Model
rm(data_hedged_returns)
gc()

# Nach Volatility Model
rm(data_hedged_vol, data_hedged)
gc()

# Nach Pairwise Creation
rm(data_for_pairs_hedged)
gc()

# Nach Correlation Model
rm(pairwise_hedged)
gc()
```

**Effekt**: Peak RAM ~400 MB (statt ~1.2 GB)
**Einsparung**: **~800 MB (66% weniger Peak RAM!)**

---

### Strategie B: Moderate Cleanup
Nur große Objekte entfernen:
```r
# Nach Hedged Phase
rm(pairwise_hedged, data_for_pairs_hedged)
gc()

# Nach Total Phase
rm(pairwise_total, data_for_pairs_total)
gc()
```

**Effekt**: Peak RAM ~600 MB
**Einsparung**: **~600 MB (50% weniger Peak RAM)**

---

### Strategie C: Minimale Cleanup
Nur am Ende jeder Use Case:
```r
# Nach Hedged Complete
rm(data_hedged, data_hedged_returns, data_hedged_vol,
   data_for_pairs_hedged, pairwise_hedged)
gc()

# Nach Total Complete
rm(data_total, data_total_returns, data_total_vol,
   data_for_pairs_total, pairwise_total)
gc()
```

**Effekt**: Peak RAM ~800 MB
**Einsparung**: **~400 MB (33% weniger Peak RAM)**

---

## Empfehlung:

**Strategie A** implementieren für maximale Effizienz!

**Warum wichtig:**
- Bei 20 Stocks: Pairwise wird ~760 MB (190 pairs × 2)
- Ohne Cleanup: Peak RAM ~2.5 GB
- Mit Cleanup: Peak RAM ~600 MB
- **Ermöglicht Skalierung auf mehr Stocks!**

---

## Implementation:

Füge nach jedem großen Schritt hinzu:
```r
message("  Cleaning up memory...")
rm(<unused_objects>)
gc(verbose = FALSE)
```

**Wo hinzufügen:**
1. Nach Zeile 189 (Returns Model trained)
2. Nach Zeile 214 (Volatility Model trained)
3. Nach Zeile 247 (Pairwise created)
4. Nach Zeile 280 (Correlation Model trained)
5. Analog für Total Use Case
