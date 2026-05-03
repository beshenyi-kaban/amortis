# AMORTIS

Mortgage loan servicing batch suite. Targets IBM Enterprise COBOL on z/OS with
DB2 and VSAM. Handles amortization schedule generation, payment posting,
delinquency, escrow analysis, payoff quotes, daily interest accrual, and
general-ledger posting.

## Module Map

| Program  | Purpose                                                   |
|----------|-----------------------------------------------------------|
| AMORT001 | Build/regen amortization schedule for a loan              |
| AMORT002 | Apply daily payment batch (P&I, escrow, fees)             |
| AMORT003 | Late charge assessment & delinquency aging                |
| AMORT004 | Payoff quote calculation                                  |
| AMORT005 | Annual escrow analysis (cushion, shortage, surplus)       |
| AMORT006 | Daily interest accrual                                    |
| AMORT007 | GL posting consolidation (batch journal extract)          |
| AMORTINQ | CICS online loan inquiry (BMS map)                        |

## Copybooks

`copy/` contains record layouts (LOAN-MASTER, PAYMENT-TXN, ESCROW-DTL,
GL-JOURNAL, RETURN-CODES) and shared working-storage (DATE-WORK, MONEY-WORK).

## Build / Run

JCL members in `jcl/` drive the batch chain. Typical daily cycle:

```
AMORTD00 -> AMORT006 (accrual)
         -> AMORT002 (payments)
         -> AMORT003 (late/aging)
         -> AMORT007 (GL extract)
```

Monthly: AMORT005. Ad-hoc: AMORT001, AMORT004.

DB2 DDL in `sql/`. Sample VSAM cluster definitions in `jcl/define/`.

## Calendar / Day-Count

Default day-count is **30/360 US** (per Fannie Mae Servicing Guide, A2-1-02).
Daily accrual jobs use 365-day basis for simple-interest products
(see AMORT006). Leap day handled per FNMA conventions.

## Money / Rounding

All money is `PIC S9(11)V99 COMP-3`. Per-currency rounding is half-up to the
cent. Intermediate interest computations use `S9(9)V9(6) COMP-3` then round.

## Status Codes

See `copy/RETCODES.cpy`. 00 = success. 04 = warning (continue). 08 = data
error (skip record). 12 = abend.
