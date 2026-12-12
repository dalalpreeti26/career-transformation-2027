# ONC-201 Demographics — Derivation Specifications

| Target variable | Source | Derivation / rule |
|---|---|---|
| `USUBJID` | `dm.csv` | Concatenate study identifier, site number, and subject identifier using hyphens. |
| `SEX` | `dm.csv` | Map `Female` to `F` and `Male` to `M`; review unexpected source values. |
| `ETHNIC` | `dm.csv` | Convert text to uppercase. |
| `RACE` | `dm.csv` | Derive from the individual race indicator variables according to the study's coding rules. |
| `BRTHDT` | `dm.csv` | Parse date of birth; any partial-date imputation must follow the approved convention. |
| `ICDT` | `ic.csv` | Parse informed-consent date. |
| `AGE` | `BRTHDT`, `ICDT` | Completed years at informed consent. |
| `AGEGR1` | `AGE` | `<65` for age below 65; `>=65` for age 65 or above. |
| `ARM` | `rand.csv` | Assigned treatment (`TRTASGN_STD`). |
| `HEIGHTBL` | `vsscr.csv` | Convert inches to centimeters where required. |
| `WEIGHTBL` | `vsscr.csv` | Convert pounds to kilograms where required. |
| `BMIBL` | `HEIGHTBL`, `WEIGHTBL` | Weight in kg divided by height in meters squared. |

## Population
The example analysis population is subjects with a matching randomization record. Confirm the protocol/SAP population definition before applying this rule in a real study.

## Continuous summaries
For `AGE`, `WEIGHTBL`, and `BMIBL`: non-missing N, mean (SD), median, minimum, and maximum.

## Categorical summaries
For `AGEGR1`, `SEX`, `RACE`, and `ETHNIC`: frequency and percentage. The denominator and treatment of missing categories must be specified in the analysis plan.

## Required checks before use
- Confirm unique subject keys and expected one-to-one/many-to-one join relationships.
- Confirm source date formats and partial-date rules.
- Confirm which vital-sign records qualify as baseline.
- Confirm units and case conventions for unit values.
- Confirm handling of missing race flags and missing categorical values.
- Confirm whether categorical percentages use all randomized subjects or non-missing subjects for each variable.
- Confirm output display conventions and rounding.
