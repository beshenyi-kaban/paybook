# PAYBOOK

Batch payroll processing library written in COBOL-85 (GnuCOBOL / IBM Enterprise
COBOL compatible). Computes gross pay, overtime, federal/state withholding,
FICA, voluntary deductions, and produces the period payroll register.

## Modules

| Program  | Purpose                                            |
|----------|----------------------------------------------------|
| PAYCALC  | Master driver; reads EMPMAST, drives calculation   |
| OVRTIM   | Overtime computation (FLSA + state premium rules)  |
| TAXCALC  | Federal/state withholding + FICA + Medicare        |
| PAYUTIL  | Date conversion, rounding, edited-name formatting  |
| PAYRPT   | Payroll register & summary report                  |

## Copybooks

`EMPREC.cpy` employee master record (fixed 250-byte F record).
`PAYREC.cpy` per-period payroll detail row.
`TAXBRK.cpy` graduated tax bracket table.
`CONST.cpy`  shared rate constants (FICA wage base, OASDI rate, etc.).

## Build

```
make            # GnuCOBOL build of all modules
make test       # runs sample EMPMAST through PAYCALC
```

JCL for z/OS execution is in `jcl/RUNPAY.jcl`.

## File layout

EMPMAST: VSAM KSDS keyed on EMP-ID (9 bytes).
PAYHIST: sequential, written each period; appended (FD with EXTEND).
TAXTBL : flat sequential, loaded at start of run.

## Pay-period semantics

Hourly employees: gross = REG-HOURS * RATE  +  OT-HOURS * RATE * 1.5.
Salaried employees: gross = ANN-SALARY / PAY-PERIODS-PER-YEAR.

Overtime threshold is 40.00 hours per workweek (FLSA standard). Premium for
hours worked > 40 is the standard 0.5 multiplier on the regular rate, applied
on top of straight-time for those hours (i.e. effective 1.5x).

Withholding uses the percentage method on annualized wages (Pub 15-T style),
with a graduated bracket table loaded from TAXTBL.

All monetary values stored COMP-3 (packed decimal) at S9(9)V99 unless noted.
Rounding is half-away-from-zero on the cent.

## Test data

`data/EMPMAST.dat` contains 12 fictional employees covering hourly, salaried,
exempt, multi-state, and high-earner (FICA cap) cases.
