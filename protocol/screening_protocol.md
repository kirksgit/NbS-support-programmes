# Programme screening specification

> Retrospective summary written in October 2026. The instructions and knowledge files the assistant actually ran are in `protocol/assistants/screener/`.

For each candidate city, find formal programmes that enable non-state actors to install, host or maintain micro-scale nature-based solutions. Combine the city and relevant authorities with intervention and support-instrument terms; use local-language equivalents. Search five tracks, namely the municipal website, the relevant utility or specialist agency, the wider web, any regional administering authority and a local-language search, because many programmes are run by a utility or regional body or are documented only in the local language. Inspect official municipal, utility and government-linked sources. Do not use model-generated summaries as evidence.

Require all eight eligibility conditions in `protocol/eligibility.csv`, including financial, fiscal, material or regulatory support. Retain one-off pilots only when recurrence, renewal, continuing budget or institutional adoption is documented. Record the programme name, structured support, operative sources, access date, screening decision and the reason for exclusion when relevant. Flag renamed programmes, duplicates, wrong-geography records and multi-jurisdiction schemes for identity reconciliation; do not merge distinct offers solely because they share an authority.

The paper assigns this screening role to the first of two custom GPTs (Supplementary note 4). The second assistant separately reassesses eligibility and extracts the programme. Researchers control inclusion decisions and adjudication.
