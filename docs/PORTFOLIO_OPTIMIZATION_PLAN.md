# Portfolio Optimierung - Implementierungsplan

**Erstellt:** 2026-02-12
**Status:** In Planung
**Ziel:** Quantile-basierte Portfolio-Optimierung mit Options-Protection

---

## Überblick

Entwicklung eines vollständigen Portfolio-Optimierungs-Frameworks basierend auf:
1. Quantile Regression Prognosen (69 Quantiles)
2. Black-Scholes Options-Pricing
3. Monte-Carlo Simulationen
4. Downside-Protection Strategien

---

## Phase 1: Vollständige Prognosen generieren 🎯 NEXT

### Ziel
Alle benötigten Prognosen für Portfolio-Optimierung erstellen.

### Komponenten

#### 1.1 Data Setup
- **Zeitraum:** 2005-01-01 bis heute (~20 Jahre Daten)
- **Aktien:** 10 DAX-Stocks (z.B. SAP, Siemens, Allianz, Mercedes, DTE, BMW, BASF, Vonovia, Adidas, Henkel)
- **Index:** DAX (^GDAXI) - nur für non-hedged use case
- **Horizon:** 21 Tage (1 Monat)

#### 1.2 Use Case 1: HEDGED (Market-Neutral)
**Ziel:** Alpha-Generation, Long/Short Strategien

**Modelle:**
- **Returns Model:** `hedged_ret` → 69 Quantiles
  - Features: Technical, Liquidity, Acceleration (nur von Stocks)
  - Keine Index-Daten benötigt

- **Volatility Model:** `fwd_sd_21` basierend auf hedged returns
  - Prognose der realisierten Volatilität

- **Correlation Model:** Pairwise correlations von hedged returns
  - 45 Paare bei 10 Stocks (ohne Index)

**Output:**
```
output/hedged_full/
  ├── returns_predictions.rds      # 69 quantiles per stock
  ├── volatility_predictions.rds   # 69 quantiles per stock
  ├── correlation_predictions.rds  # 69 quantiles per pair
  └── metadata.rds
```

#### 1.3 Use Case 2: TOTAL (Market-Directional)
**Ziel:** Total Returns inkl. Market Exposure, Options-Pricing

**Modelle:**
- **Returns Model:** `log_ret` → 69 Quantiles
  - Features: Technical, Liquidity, Acceleration
  - **Inkludiert:** 10 Stocks + DAX Index

- **Volatility Model:** `fwd_sd_21` basierend auf total returns
  - Benötigt für Black-Scholes
  - 10 Stocks + 1 Index = 11 Prognosen

- **Correlation Model:** Pairwise correlations inkl. Index
  - 55 Paare bei 11 Assets (10 Stocks + Index)

**Output:**
```
output/total_full/
  ├── returns_predictions.rds      # 69 quantiles per stock + index
  ├── volatility_predictions.rds   # 69 quantiles per stock + index
  ├── correlation_predictions.rds  # 69 quantiles per pair
  └── metadata.rds
```

#### 1.4 Script: `step6_full_predictions.R`

**Struktur:**
```r
# Config
STOCKS <- c("SAP.DE", "SIE.DE", "ALV.DE", "MBG.DE", "DTE.DE",
            "BMW.DE", "BAS.DE", "VNA.DE", "ADS.DE", "HEN3.DE")
FROM_DATE <- as.Date("2005-01-01")
TO_DATE <- Sys.Date()
TRAIN_END <- Sys.Date() - 365  # 1 Jahr Test-Period
TEST_START <- TRAIN_END + 21
TAU <- DEFAULT_TAU  # 69 quantiles

# === USE CASE 1: HEDGED ===
# ... (wie step2a, aber mit mehr Daten)

# === USE CASE 2: TOTAL ===
# ... (neu, inkl. Index)

# === SAVE OUTPUTS ===
# Strukturiert für Portfolio-Optimierung
```

**Laufzeit:** ~10-15 Minuten (3 models × 2 use cases × 69 quantiles)

---

## Phase 2: Black-Scholes Options Pricing 📊

### Ziel
Put-Options Preise berechnen für Downside-Protection.

### Komponenten

#### 2.1 Black-Scholes Implementation
**File:** `R/06_portfolio/options_pricing.R`

**Funktionen:**
```r
calc_bs_put_price(S, K, T, r, sigma, q = 0)
# S = Spot price (aktueller Kurs)
# K = Strike price (aus Quantiles)
# T = Time to maturity (21/252)
# r = Risk-free rate (z.B. 0.02)
# sigma = Implied volatility (aus Prognosen)
# q = Dividend yield (optional)

calc_put_prices_from_quantiles(predictions, spot_prices, quantiles = c(0.05, 0.10))
# Berechnet Put-Preise für verschiedene Strike-Levels
# Strike = Spot * quantile prediction
# Sigma = median volatility prediction

calc_protection_cost(portfolio_value, put_prices, coverage_level = 0.95)
# Gesamtkosten für Portfolio-Protection
```

#### 2.2 Verwendung der Quantile-Prognosen

**Strike-Auswahl:**
- **5%-Quantile:** Aggressive Protection (günstiger, weniger Schutz)
- **10%-Quantile:** Moderate Protection
- **1%-Quantile:** Maximum Protection (teurer)

**Volatility Input:**
- Median der prognostizierten Volatility-Distribution
- Oder konservativ: 75%-Quantile für höhere Protection

#### 2.3 Script: `step7_options_pricing.R`
Berechnet Put-Preise basierend auf step6 Predictions.

---

## Phase 3: Portfolio Simulationen 🎲

### Ziel
Monte-Carlo Simulationen für verschiedene Portfolio-Strategien.

### Komponenten

#### 3.1 Simulation Framework
**File:** `R/06_portfolio/monte_carlo.R`

**Funktionen:**
```r
simulate_portfolio_returns(
  quantile_predictions,   # Aus step6
  correlation_matrix,     # Aus step6
  n_simulations = 10000,
  horizon = 21
)
# Generiert korrelierte Returns basierend auf Quantile-Verteilungen

calc_portfolio_metrics(simulated_returns, weights)
# Expected Return, VaR, CVaR, Sharpe Ratio, Max Drawdown

compare_strategies(
  base_portfolio,
  protected_portfolio,
  protection_cost
)
# ROI mit vs. ohne Put-Protection
```

#### 3.2 Strategien

**1. Long-Only (Market-Directional)**
- 10 Stocks basierend auf total returns
- Equal-weight oder optimiert
- Optional: Put-Protection

**2. Market-Neutral (Hedged)**
- Long/Short basierend auf hedged returns
- Beta-neutral zum DAX
- Alpha-fokussiert

**3. Protected Portfolio**
- Long-Only + Put-Options
- Verschiedene Protection-Levels (95%, 90%, 85%)
- Cost-Benefit Analyse

#### 3.3 Output-Metrics

Für jede Strategie:
- **Return Distribution:** Mean, Median, Quantiles
- **Risk Metrics:** VaR (95%, 99%), CVaR, Max Drawdown
- **Risk-Adjusted:** Sharpe, Sortino, Calmar Ratio
- **Protection Cost:** Annualisierte Kosten der Put-Options
- **Breakeven:** Wann lohnt sich Protection?

#### 3.4 Script: `step8_portfolio_simulation.R`
Monte-Carlo für alle Strategien + Vergleich.

---

## Phase 4: Backtesting Framework ⏮️ (Später)

### Ziel
Walk-forward Backtesting mit monatlichem Rebalancing.

### Komponenten (Grob-Planung)

**Walk-Forward Setup:**
- Rolling window: 5 Jahre Training
- Test: 1 Monat
- Rebalancing: Monatlich
- Zeitraum: 2010-2024 (~14 Jahre)

**Kostenfaktoren:**
- Transaction costs (5 EUR pro Trade)
- Bid-Ask Spread
- Tax (27.5% auf Gewinne)
- Options premiums

**File:** `R/07_backtest/walk_forward.R`

---

## Datenstruktur

```
finprog_hedged/
├── R/
│   ├── 03_models/          ✅ Quantile Regression (done)
│   ├── 04_training/        ✅ CV Framework (done)
│   ├── 06_portfolio/       🎯 NEXT: Options + Simulation
│   │   ├── options_pricing.R
│   │   └── monte_carlo.R
│   └── 07_backtest/        ⏳ Later: Walk-forward
│       └── walk_forward.R
├── inst/scripts/
│   ├── step4_test_linear_qr.R       ✅ (paused)
│   ├── step5_run_cv.R                ✅ (paused)
│   ├── step6_full_predictions.R      🎯 NEXT
│   ├── step7_options_pricing.R       📊 Phase 2
│   └── step8_portfolio_simulation.R  🎲 Phase 3
└── output/
    ├── hedged_full/        # Use Case 1 predictions
    ├── total_full/         # Use Case 2 predictions
    ├── options_prices/     # Put premiums
    └── simulations/        # MC results
```

---

## Implementierungs-Reihenfolge

### Morgen (Tag 1): Full Predictions
1. ✅ Script `step6_full_predictions.R` erstellen
2. ✅ Use Case 1 (Hedged) mit 10 Stocks, 2005-heute
3. ✅ Use Case 2 (Total) mit 10 Stocks + Index
4. ✅ Alle 3 Modelle (returns, vol, corr) × 2 use cases
5. ✅ Outputs speichern + validieren

**Deliverable:** Vollständige Prognosen für Portfolio-Optimierung

### Tag 2: Options Pricing
1. Black-Scholes Implementation
2. Strike-Preise aus Quantiles berechnen
3. Put-Premiums für verschiedene Protection-Levels
4. Visualisierung: Cost vs. Protection

**Deliverable:** Options-Pricing Modul

### Tag 3: Monte-Carlo Simulation
1. Simulation Framework
2. Strategie-Definitionen
3. Metriken-Berechnung
4. Vergleich: Long-Only vs. Protected vs. Market-Neutral

**Deliverable:** Portfolio Simulationen + Report

### Tag 4+: Backtesting (Optional)
Walk-forward Framework mit realistischen Kosten.

---

## Offene Fragen

1. **Risk-Free Rate:** Welchen Wert für Black-Scholes? (z.B. 2% oder EUR Staatsanleihen)
2. **Dividend Yields:** Inkludieren oder vernachlässigen?
3. **Rebalancing:** Monatlich ausreichend oder flexibler?
4. **Protection-Level:** 95%, 90%, oder beide testen?
5. **Portfolio-Größe:** Fixed 10k EUR oder skalierbar?

---

## Technische Notes

### Linear QR Status
- ⏸️ **Pausiert** - Singularity Issues
- Funktioniert prinzipiell, aber Matrix rank problems
- **TODO später:** Aggressivere Feature-Selektion oder PCA
- Für jetzt: Ranger-Modelle funktionieren einwandfrei

### Performance Optimierung
- Ranger mit 500 trees: ~2-3 Min pro Modell
- 6 Modelle total: ~15-20 Min Gesamtlaufzeit
- Parallelisierung möglich falls nötig

### Dependencies zu prüfen
- `RQuantLib` für Black-Scholes (bereits in DESCRIPTION)
- Eventuell `PerformanceAnalytics` für Portfolio-Metriken
- `ggplot2` für Visualisierungen

---

## Success Criteria

**Phase 1 (Full Predictions):**
- ✅ 2 × 3 = 6 Modelle erfolgreich trainiert
- ✅ Alle Outputs gespeichert und validiert
- ✅ Coverage-Checks zeigen gute Kalibrierung

**Phase 2 (Options):**
- ✅ Put-Preise realistisch (Plausibility Checks)
- ✅ Verschiedene Strike-Levels berechnet
- ✅ Cost-Struktur verstanden

**Phase 3 (Simulation):**
- ✅ MC-Simulationen laufen stabil
- ✅ Strategien zeigen unterscheidbare Charakteristika
- ✅ Protection vs. Cost Trade-off klar visualisiert

**Phase 4 (Backtest):**
- ✅ Walk-forward über mehrere Jahre
- ✅ Realistische Kosten inkludiert
- ✅ Out-of-sample Performance validiert

---

## Nächste Schritte (Morgen)

1. **Script erstellen:** `inst/scripts/step6_full_predictions.R`
2. **10 DAX Stocks auswählen** und testen ob Daten verfügbar
3. **Download + Feature Engineering** für 2005-heute
4. **Training:** Alle 6 Modelle
5. **Validation:** Coverage checks
6. **Save:** Strukturierte Outputs

**Geschätzte Zeit:** 2-3 Stunden Entwicklung + 20 Min Laufzeit

---

**Ende des Plans** 🎯
