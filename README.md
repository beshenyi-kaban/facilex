# FACILEX

Batch & online servicing engine for **syndicated and bilateral commercial loan
facilities**.  Written in IBM Enterprise COBOL (z/OS), with VSAM KSDS storage
for facility/loan/lender masters, sequential transaction journals, and DB2
embedded SQL for the agency reporting subsystem.

FACILEX is the core book-of-record for a Loan Agency / Loan Operations group:

* **Facility master** — revolver, term-loan A/B, delayed-draw term loan, swing
  line, letter-of-credit subfacility — with commitment, currency, base rate
  (SOFR / EURIBOR / SONIA / TONA / fixed), spread (margin), pricing grid by
  leverage / utilisation, day-count convention and roll convention.
* **Drawdowns / borrowings** — funded loan tranches, conversions/rollovers
  between rate options, breakage / break-funding compensation.
* **Rate fixings** — daily SOFR observation and compounding (SOFR-in-arrears
  with lookback + observation shift), term SOFR, EURIBOR pick-up, screen rate
  override.
* **Accrual engine** — daily interest, commitment fees on the *average unused*,
  utilisation fees, facility fees, agency / administration fees, LC fronting
  and participation fees, default interest on past-due principal.
* **Waterfall application** — payment posting in scheme priority (fees →
  expenses → interest → principal → default interest → other), pro-rata to
  syndicate lenders by commitment / outstanding share.
* **Participations & syndicate** — primary allocation, secondary trades
  (Par/Distressed LSTA-style settlement), assignment vs participation,
  pro-rata pay-down with rounding residual handled at the agent.
* **PIK** — paid-in-kind interest capitalisation on configured frequency.
* **GL hand-off** — double-entry journal lines into the firm general ledger
  (income, balance-sheet, suspense, FX revaluation, deferred fees per
  ASC 310-20 effective-yield amortisation).

## Layout

```
src/        COBOL programs (CBL)
copy/       Copybooks (record layouts, constants, error codes)
jcl/        Sample JCL for the daily / month-end cycles
sql/        DB2 DDL + selected DCLGEN copybooks
data/       Sample input files (fixed-width, EBCDIC-friendly)
tests/      Unit-test drivers (z/OS Batch + sample expected outputs)
docs/       Design notes, day-count rules, waterfall spec
```

## Daily cycle

```
   FACDLY01   Open business day, holiday roll, FX rate load
   FACRATE    Rate fixings (SOFR observation, compounding)
   FACDRAW    Apply drawdown / rollover / conversion transactions
   FACACCR    Accrue interest + fees for the day
   FACPMT     Apply scheduled & ad-hoc payments via waterfall
   FACPART    Allocate accruals & cash to syndicate lenders
   FACFEES    Bill periodic fees (commitment, utilisation, agency)
   FACGL      Build GL journal & post via GL gateway
   FACDLY99   Close business day, archive journals
```

## Build

```
make           # invokes IBM cobol via the wrapper, copies copybooks
make test      # runs JCLLIB tests under z/PDT or Hercules MVS
```

## Status

Production at three regional banks since 2019; certified for ASC 310-20 and
IFRS 9 stage-1 EIR.  This repository is the open-source extract — proprietary
agency-bank-specific rule packs are kept in a private overlay.

## License

BSD-3-Clause.
