# The income tax base: an experiment on US data

The general model applies each country's income tax schedule to an approximation of taxable income. This
document explains why an approximation is needed, describes the ways one can be built, and reports an
experiment, on the Saez–Zucman US data, that measures how far each approximation is from a better-informed
answer. The experiment is `test/src/taxdelta/general/experiments/UsIncomeTaxBaseExperiment.scala`.

## Motivation

### We know how income is distributed, but not taxable income

For every country, the general model knows the distribution of **pretax national income** by g-percentile:
each group's lower threshold and average income, from WID (`ptinc`) and Gethin & Fisher-Post. From these,
`GroupExcessCurve` builds each group's excess curve, X(t) = E[max(x − t, 0)], and a schedule's average tax on
a group is computed from it.

But a schedule applies to **taxable income**, and we have no taxable-income distribution by group outside the
US. (WID's fiscal income, `fiinc`, covers 26 of the 36 supported countries but mostly ends in 2010–15, and it
is income reported to tax authorities, before deductions and allowances.) The two concepts differ in several
ways:

1. **What counts as income.** Pretax national income includes items that no tax return reports: retained
   corporate earnings, employer social contributions, imputed rents, pension accruals. Taxable income
   excludes these and subtracts allowances and deductions. It also includes realized capital gains, which
   national income doesn't.
2. **The unit.** WID's series used here (`999j`) are for adults with couples' income split equally, restated per
   head of the whole population: each adult's income is multiplied by adults / population (about 0.77 in
   France). Taxable income belongs to a tax unit, an individual or a couple depending on the country, at its own
   income.
3. **The ranking.** People ordered by pretax income are not in the same order by taxable income. Within a
   pretax group, taxable incomes vary.

For the US, Saez and Zucman's workbook has taxable-income excess curves by group (`databig`, columns
`taxinc_*`) from IRS microdata. Those curves are what core's income tax instrument uses.

### We can't treat capital income preferences properly either

Core's instrument also shields capital gains and dividends from bracket changes. The US taxes them at
preferential rates, so changing the ordinary brackets doesn't change their tax. With the preference levers at
current law, core's change in tax for a group is

    ΔT(g) = ΔS(g) · (1 − [fiscalCapitalGains(g) + fiscalDividends(g)] / fiscalIncomeIncludingCapitalGains(g))

where ΔS(g) is the schedule change applied to the group's taxable-income curve. This needs each group's
realized capital gains and dividends as a share of its fiscal income. The preference rate itself is needed
only for the levers that tax gains or dividends at ordinary rates. However, it would also be needed to
calibrate the base consistently: with preferred income shielded from the schedule, current tax becomes the
schedule on ordinary income plus the preference rate on preferred income.

We don't have this composition outside the US. Gethin–Fisher publish only pretax income, taxes and transfers
by group. WID has dividends or gains by group only for the US (2015), Canada (2000), Spain (2012, gains only),
Japan (2010) and Korea (2016), at coarse percentiles. Dividend tax rates are in the OECD Tax Database (Table
II.4); capital gains rates are in the EY and PwC guides. Neither is any use without the composition data.

Gethin and Fisher-Post simulated each country's income tax from statutory schedules, including preferential
rates on dividends and gains. They must have had, or imputed, both a conversion from pretax to taxable income
and the composition of income by group. Asking them for those intermediate data is the most promising way to
improve the general model's income tax.

## Three ways to approximate taxable income

The general model doesn't model taxable income directly. Instead, it calibrates a simple transformation so
that the current schedule reproduces the income tax actually collected. Each group's current rate is always
the observed one. The transformation matters only for how a schedule change becomes a change in each group's
tax. There are three simple transformations:

- **Squash: scale the tax.** tax = k · S(taxable income). This is the same as keeping the thresholds and
  multiplying every rate by k. It's the natural model when the gap scales with tax (credits proportional to
  tax, evasion). It needs a taxable-income distribution, so it's available only for the US.
- **Stretch: scale the income.** taxable = λ·x, so the excess curve becomes λ·X(t/λ) (`ScaledExcessCurve`).
  This is the same as multiplying every rate by λ and stretching every threshold to t/λ in pretax terms. It
  amounts to a deduction proportional to income: (1 − λ) of everyone's income is excluded. Under a
  progressive schedule, it cuts tax by more than λ at the bottom and by about λ at the top. **This is what the
  general model does now** (λ is `paramIndividualIncomeTaxCalibratedBaseShareOfIncome`).
- **Shift then stretch: subtract an allowance, then scale.** taxable = λ·max(x − A, 0), so the excess curve
  becomes λ·X(A + t/λ). The allowance A stands for lump-sum allowances (the way personal allowances mostly
  work), and λ for proportional deductions and everything else. A can be fitted to the observed rates by
  group, and λ to total revenue.

A consequence of stretching, for users of the bracket editor: in France, with λ = 0.547, the threshold of
€245.5k in the "60% above 10× average income" plan bites at an adult's own pretax national income of
€245.5k / 0.547 ≈ €449k, ten times the average adult's.

**Units matter.** The general model's group incomes are per head of the whole population (WID's `999j`:
each adult's own income times adults / population, 0.768 in France). Statutory thresholds are in adults' own
incomes, so the schedule must be applied to adults' own incomes, the per-head amounts divided by the adult
share. An earlier version applied it to the per-head amounts directly, which put everyone too low in the
brackets. Recalibrating λ fixed total revenue but not where reforms bite: it overstated bottom-bracket reforms by
up to about 30% and understated top-rate reforms by up to about 20%. That version also claimed, wrongly, that
the per-head restatement was harmless under a pure stretch. It isn't, because tax isn't proportional to
income. (The US experiment below is unaffected: Saez–Zucman's data are in adults' own incomes.)

## The experiment

### Design

Everything runs on Saez–Zucman's 2018 US data (core's `SaezZucman2019Context`), so the method is the only
thing that varies.

**The reference** is core's income tax instrument, which combines IRS taxable-income curves with the capital
gains and dividends carve-out.

**The approximations** see only what the general model sees for other countries: each group's pretax
threshold and average, made into `GroupExcessCurve`s. They are:

| Method | Base | Carve-out |
|---|---|---|
| IRS curves, no carve-out | core's taxable-income curves | no |
| stretch (the general model) | λ·x | no |
| shift+stretch | λ·max(x − A, 0) | no |
| stretch + carve-out | λ·x | yes, using the US composition data |
| shift+stretch + carve-out | λ·max(x − A, 0) | yes, using the US composition data |

The carve-out rows show what the general model could do if it had the composition data.

**Calibration target.** Saez–Zucman's observed income tax (`ditax`) is 1.105 times what the federal schedule
collects on the IRS curves. Most of the difference is probably state and local income tax, which the
federal schedule doesn't model. Calibrating to observed revenue would inflate every calibrated method by
that ratio. So the methods are calibrated to what the federal schedule collects on the IRS curves, and differ
from the reference only in the shape of the base. A is chosen on a grid of $0–120k, in $1k steps, to best fit
the schedule's tax by group on the IRS curves; λ is then set to match the total.

**Reforms** (schedule changes only):
- a 60% rate above 10× average income;
- every rate up 1 point;
- the bottom rate cut from 12% to 10%;
- the Obama, Sanders and Warren income tax schedules from the workbook's presets.

Changes are reported in points of income (pretax income plus taxable capital gains, SZ's denominator), for
revenue overall and by band.

### How to run it

    ./mill general.jvm.test.runMain taxdelta.general.experiments.UsIncomeTaxBaseExperiment

It prints the calibrated parameters, the taxable and preferred-income shares by band, and one table per reform.
It is a runnable program in the test module, not a test, so `./mill __.test` doesn't run it.

### Results (as of 2026-11-29)

Calibrated values: λ = 0.612 (stretch); A = $11,000 per adult and λ = 0.672 (shift+stretch). The best-fitting
A is close to the 2018 single-filer standard deduction of $12,000, perhaps by coincidence. Compared with the
schedule's tax by group on the IRS curves, the RMS error of baseline rates (income-weighted) is 2.3 points
for stretch and 1.7 points for shift+stretch.

The IRS data show the scaling that the approximations stand in for:

| Band | Taxable income / income | Capital gains and dividends / fiscal income |
|---|---|---|
| P0–50 | 0.274 | 0.009 |
| P50–90 | 0.535 | 0.018 |
| P90–99 | 0.548 | 0.070 |
| P99–99.9 | 0.536 | 0.223 |
| P99.9–100 | 0.544 | 0.559 |

So taxable income is about a quarter of income in the bottom half, and a flat 54% above the median. That's
more like a shift at the bottom and a stretch above it. Capital income is concentrated at the very top.

Revenue change, in points of income:

| Reform | SZ reference | IRS, no carve-out | Stretch | Shift+stretch | Stretch + carve-out | Shift+stretch + carve-out |
|---|---|---|---|---|---|---|
| 60% above 10× avg income | +0.89 | +1.71 | +1.24 | +1.41 | +0.53 | +0.62 |
| Every rate +1 point | +0.44 | +0.50 | +0.60 | +0.57 | +0.54 | +0.50 |
| Bottom rate 12% → 10% | −0.47 | −0.49 | −0.83 | −0.75 | −0.80 | −0.72 |
| Obama schedule | +0.84 | +1.00 | +0.95 | +0.95 | +0.79 | +0.78 |
| Sanders schedule | +2.82 | +3.97 | +3.82 | +3.90 | +2.78 | +2.75 |
| Warren schedule | +1.19 | +1.95 | +1.42 | +1.62 | +0.73 | +0.85 |

Selected changes by band, in points of each band's income:

| Reform, band | SZ reference | Stretch | Shift+stretch | Stretch + carve-out | Shift+stretch + carve-out |
|---|---|---|---|---|---|
| Every rate +1, P0–50 | +0.27 | +0.61 | +0.39 | +0.61 | +0.38 |
| Bottom rate 12→10%, P0–50 | −0.54 | −1.13 | −0.77 | −1.13 | −0.77 |
| 60% top rate, P99–99.9 | +3.18 | +0.90 | +1.29 | +0.63 | +0.90 |
| 60% top rate, P99.9–100 | +5.00 | +10.56 | +11.79 | +4.28 | +4.81 |
| Sanders, P99.9–100 | +6.19 | +13.30 | +14.80 | +5.35 | +5.97 |

### Findings

1. **At the top, the capital income carve-out matters most.** Without it, every method roughly doubles the
   top 0.1%'s rate change, even with the IRS curves themselves. With it, the top 0.1% comes out about right.
   For broad reforms, total revenue also gets close (Sanders +2.78 vs +2.82, Obama +0.79 vs +0.84).
2. **Even with the carve-out, top-only reforms come out too low,** because P99–99.9 is badly undershot
   (+0.63 vs +3.18 for the 60% reform). A likely cause, not verified, is that the pretax group curves treat
   each narrow group as having about the same income. The IRS curves come from microdata, in which some
   people in P99–99.9 have far more taxable income than their group's average.
3. **Pure stretch roughly doubles the effect of reforms on the bottom half.** This is the proportional-deduction
   problem: real allowances are mostly lump sums.
4. **Shift+stretch halves that error with no new data.** For other countries, A could be fitted to
   Gethin–Fisher's observed income tax rates by group, which the general model already has.

### Caveats

- One country, one year.
- The reference is itself an approximation: interpolated taxable-income curves, and the average marginal
  rates core uses.
- For other countries, A would be fitted to Gethin–Fisher's rates, which are the output of their own
  microsimulation, so A would absorb their modeling choices.

## Implications for the general model

- **Shift+stretch** is a cheap improvement that needs no new data. It mostly helps reforms that reach the
  bottom and the middle.
- **The capital income carve-out** is what top-bracket reforms need most. It needs the income composition by
  group, which is a reason to ask Gethin and Fisher-Post for their intermediate data (the composition, and
  their conversion from pretax to taxable income).
- **Top-only reforms** would remain understated after both changes. Fixing that probably needs a way to
  represent the spread of incomes within groups.
