# Source-linked extraction specification

> Retrospective summary written in October 2026. The instructions and knowledge files the assistant actually ran are in `protocol/assistants/verifier/`.

Reassess the candidate's eligibility against the eight conditions. Read the operative regulations, application documents and official programme materials directly. Extract the 75-variable instrument in `protocol/codebook_75.csv`. Retain the original-language passage, URL, access date and evidence note for each value; distinguish programme facts from independently sourced context.

Prefer direct statements. Use inference only when a transparent, labelled documentary chain supports the value. Code `No` only for an explicit exclusion or an authoritative closed list. Code `Not stated` when the accessible sources neither state the feature nor support defensible inference. Keep failed retrieval distinct from documentary silence. Keep programme identity, geography, responsible authority and operative period aligned with the passage.

Keep eligibility, technical support, payment timing, maintenance responsibility, maintenance support and monitoring as separate constructs. Evidence linkage is not proof of correct interpretation.

After this first extraction, the LLM recoded the corpus in July 2026, coding each programme twice independently from the full text of its sources and settling disagreements against the sources in a third pass, which gave the first round of coding. That round was tested against the human coding of 122 programmes, the coding rules were refined where they had allowed different readings, and a second round in August 2026 checked every value again against its live source. Every coded cell therefore carries its source URL and access date and, wherever a passage states the value, a quotation of that passage.

For independent human recoding, hide the original values. For the source-validation reviews, disclose programme identity, the coding rule and search instructions but hide the stored value; freeze both references before unmasking. Resolve disagreements against live sources and the governing rule. Store corrections separately. Shared-dossier rereview is source-harmonised repeatability, not independent inter-rater reliability.
