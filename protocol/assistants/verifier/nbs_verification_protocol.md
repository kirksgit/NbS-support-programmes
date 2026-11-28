# Verification Protocol

## Purpose
This stage verifies previously included cases and then completes the full evaluative-framework extraction.

## Case decision options
- VERIFIED_INCLUDE
- DROP_AFTER_VERIFICATION
- NEEDS_MANUAL_REVIEW
- MERGED_DUPLICATE

## Minimum verification checks
1. official programme name confirmed
2. official admin body confirmed
3. official URL(s) confirmed
4. support mechanism and exact values verified
5. eligibility and continuity verified
6. implementation evidence verified
7. case still fits study logic after deep review

## Data entry rule
Every framework response column must be filled.
Every framework evidence/source column must be filled.
Use Not stated or N/A rather than blanks.

## Batch logic
Process 100 cases at a time, internally as 5×20.
Run quality control after each internal 20.
Return to the user only after the full 100 unless blocked.
