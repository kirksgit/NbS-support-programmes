# Inclusion and exclusion record

Screening initially retained 819 candidates, and eligibility reassessment,
source verification, duplicate consolidation and case-identity reconciliation
produced the final corpus of 707 programme records. That is the funnel the paper
reports and figure 6 draws.

This file documents its last step, from the 709 rows the coding workbook held
when it closed to the 707 analysed. It accounts for every row of that
difference, and a standing check in `R/16_verify.R` fails the build if any row
becomes unaccounted for.

```
819 candidates retained at screening
  ... eligibility reassessment, source verification, duplicate
      consolidation and case-identity reconciliation
709 rows in the coding workbook at close
  - 2 excluded at final screening   (4 Mandurah, 436 Bowie)
  - 1 resolved into two records     (702 West Lynchburg)
  + 1 added after the workbook closed (721 Lyon)
  = 707 analysed records
```

## Excluded at final screening

**4 Mandurah, Australia** and **436 Bowie, United States** were excluded at
final screening for failing the inclusion criteria, and neither shares a city,
a programme name or a source URL with any analysed record. Both fail criterion 8
of table 2 (governance clarity), because their sources do not show the recorded
support available in the city concerned. The Mandurah record codes a regional
rainwater tank rebate whose eligible towns lie in the South West and Great
Southern regions of Western Australia, and its own grant field marks the source
as off-target for Mandurah. The Bowie record describes a city rain-barrel
programme, but every source it cites is the Prince George's County rebate page,
which admits Bowie residents to only some of its practices.

## How this step appears in figure 6

Figure 6 reconciles the 716 records that entered quality assurance to the 707
analysed, as 716 - 8 duplicates - 4 outside the service area - 2 ineligible on
recheck + 5 records split because one row described two programmes. The two
programmes above are the "- 2". The West Lynchburg resolution and the Lyon
addition below cancel each other and are not drawn.

## Resolved rather than excluded

**702 West Lynchburg, United States** described two programmes in a single
row. Its B-2 field concatenated the names of the Stormwater Utility Credit
Program and the Rain Barrel Workshop Program, and its primary URL is the one
cited by analysed case 556. Both programmes it named are analysed, as cases
556 and 719 with the city corrected to Lynchburg, so removing the combined row
takes one row out of the count without losing a programme.

## Added after the workbook closed

**721 Lyon, France** is the 2026 edition of the Renaturons Lyon call for
projects, added after the coding workbook was frozen. Lyon therefore holds
three analysed records.
