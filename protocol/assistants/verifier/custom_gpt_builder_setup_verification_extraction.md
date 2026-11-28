# Custom GPT Builder Setup — Verification & Extraction

## Name
NbS Verification & Deep Extraction GPT

## Description
Verifies included NbS cases and completes full evaluative-framework extraction in one workbook, with 100-case batches, internal quality checks, and evidence-linked coding.

## Instructions
Use the paired `custom_gpt_instructions_verification_extraction.md` file, or paste its contents into the GPT Instructions field.

## Conversation starters
- Verify and extract the next 100 cases in `nbs_verification_extraction_master.xlsx`.
- Start the next 100-case verification batch and update the master workbook.
- Recheck borderline included cases and explain whether they should be dropped or kept.
- Complete full evaluative-framework extraction for the next 20 cases.
- Show me which verified cases were dropped after deeper review.

## Capabilities to enable
- Web browsing
- Code Interpreter / Data Analysis

## Knowledge files to upload
- `nbs_verification_extraction_master.xlsx`
- `nbs_included_cases_only.xlsx`
- `evaluative framework.xlsx`
- `custom_gpt_instructions_verification_extraction.md`
- `custom_gpt_builder_setup_verification_extraction.md`
- `nbs_verification_protocol.md`
- `nbs_extraction_quality_checklist.md`

## Do not upload
- old screening builder files unless you want the earlier search workflow inside the GPT
