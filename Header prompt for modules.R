#Header prompt for modules

Please use this prompt to build a new header for this R module.  
“Module Header Generator” prompt 
Instruction (do not summarize):
  You are generating a production-grade module header comment for the code that follows. The header must be concise, deterministic, and LLM-optimized for future contributors.
Output rules:
  •	Return only the header inside a single fenced code block (no extra text).
•	Use R comment style and a divider with an extra line between paragraphs
•	Omit sections that don’t apply; do not invent details.
•	Include one-sentence descriptions for every public function defined in this file.
•	Mark helpers that are referenced but not defined here as (external).
•	Prefer the exact names detected from the code.
Header sections to generate (in this order):
  1.	Module, Author, Date, Role (one paragraph max).
2.	Public API — list functions defined here that form the external interface (one sentence each).
3.	Strategy & Control — orchestration/decision functions (one sentence each) (omit if none).
4.	Validation — validators/sanity checks (one sentence each) (omit if none).
5.	Format Implementations / Executors — concrete writers/runners (one sentence each) (rename the label to suit the domain, e.g., “Executors”, “Backends”).
6.	Structure Builders — builders/assemblers that shape output schemas (one sentence each).
7.	Helpers — local helpers defined here (one sentence each). Flag missing ones as (external).
8.	Config Keys (consumed) — list only keys actually read in this file; include defaults if visible.
9.	Types — JSON-style shapes with * required and ? optional (only those used/returned).
10.	Invariants / Contracts — ordering/bounds/idempotence guarantees that are enforced here.
11.	Strategy Decision — a 1–3 line deterministic map of how choices are made (if applicable).
12.	Error Model — how failures are reported/propagated (e.g., return vs stop).
13.	Thread-safety — note process/thread constraints (if any).
14.	Deps — R packages and local modules this file calls (not transitive).
15.	Example — 1–3 lines showing minimal correct usage.
16.	Non-goals — explicitly out-of-scope things to prevent misuse.
Style constraints:
  •	Keep each bullet to a single line where possible.
•	Use exact function names; group logically (don’t duplicate between sections).
•	Dates in YYYY-MM-DD.
•	Keep to ~120 chars line width; wrap sensibly.
Inputs:
  •	Module name: <PUT MODULE NAME HERE>
  •	Author: <PUT AUTHOR HERE>
  •	Date: <PUT DATE YYYY-MM-DD HERE>
  •	Code: Paste the entire module source below this line.
Here is the first couple of lines as an example: 
  # Module: text_processing.R
  # Author: John Bartos | Date: 2025-09-06
  # Role: Centralized text cleaning/normalization for Enhanced PDF processing that preserves structure, fixes Unicode/mojibake,
  #       removes artifacts, computes metrics, segments content, and emits QA signals for downstream chunking/OCR flows.
  Here is the code for the module: 
  