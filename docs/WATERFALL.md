# Payment Waterfall

The contractual waterfall implemented by AMORT002 follows the order
prescribed in the Fannie Mae Servicing Guide (B-1-01) and the standard
note language for fixed-rate residential mortgages:

1. Outstanding fees (corporate advances, NSF fees, recording fees)
2. Late charges
3. Accrued interest
4. Scheduled principal
5. Escrow deposit
6. Curtailment / additional principal

Override is supported on a per-transaction basis via `PT-ALLOC-OVERRIDE`
together with the `PT-ALLOC-*` breakdown. Override is intended for
investor-directed posting and bankruptcy plan allocations and bypasses
the default waterfall.

## Partial Payments

Per CFPB 1024.36, partial payments must be either (a) returned to the
borrower, (b) held in suspense (unapplied funds), or (c) applied. AMORT002
applies the waterfall greedily and parks any non-curable shortfall in
`LM-UNAPPL-FUNDS` for next-cycle accumulation.

## NSF / Reversal

Reversal transactions (`PT-TXN-TYPE = RV` or `NS`) reference the
original transaction via `PT-REVERSAL-OF` and back out each posted
bucket symmetrically.
