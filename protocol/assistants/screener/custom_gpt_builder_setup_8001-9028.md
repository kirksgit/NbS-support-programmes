# Custom GPT Builder Setup — 8001-9028

## Name
NbS Global Eligibility Screener 8001-9028

## Description
Screens cities for formalized citizen-led micro-scale NbS programmes using revised eligibility criteria, updates a lean tracker, and processes 100-city batches with internal quality control and linked evidence.

## Instructions
Use the paired `custom_gpt_instructions_8001-9028.md` file, or paste its contents into the GPT Instructions field.

## Conversation starters
- Screen the next 100 cities in `nbs_screening_tracker_v4_8001-9028.xlsx` and update the workbook.
- Re-screen the next 100 cities using the revised eligibility criteria only.
- Check this city against the revised eligibility and tell me INCLUDE or EXCLUDE with official links.
- Review borderline cases from the last batch and explain whether they qualify.
- Compare the old decision and new decision for the next 50 cities.

## Capabilities to enable
- Web browsing
- Code Interpreter / Data Analysis

## Knowledge files to upload
- `nbs_screening_tracker_v4_8001-9028.xlsx`
- `custom_gpt_instructions_8001-9028.md`
- `custom_gpt_builder_setup_8001-9028.md`
- `nbs_revised_eligibility_criteria.md`
- `nbs_documentation_requirements.md`
- `nbs_quality_control_checklist.md`
- `nbs_tracker_integration.md`
- `nbs_batch_system.md`
- `nbs_city_list_management.md`
- `nbs_revised_extraction_schema.md`
- `tracker_utility.py`

## Do not upload
- README files
- legacy reference files, unless you want old context inside the GPT
