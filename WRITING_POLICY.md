# Writing policy

Write for researchers and engineers who may know GAMs but not this harness.
State observable behavior before implementation detail. Use plain, direct
language and the established terms *project*, *definition*, *dataset*,
*model*, *comparison*, *work item*, *artifact*, and *resolved identity*.

Document inputs, outputs, side effects, constraints, and failure modes when
they affect callers. Keep examples short and valid. Do not claim that a fit
converged merely because it produced finite values, and do not generalize
Gaussian-only core behavior to every family.

Avoid marketing language, filler, unnecessary headings, invented terminology,
and explanations that merely restate syntax. Check every technical claim
against the implementation. Keep AI disclosure in `AI_PROVENANCE.md` and
publication metadata rather than ordinary technical documentation.

Never write a bibliographic reference from memory. Retrieve every entry added
to `inst/methods/references.bib`, and every reference given in documentation,
methods templates, docstrings, or comments, from a bibliographic database
such as Crossref, PubMed, or the publisher's DOI record during the same task.
Copy authors, year, title, venue, volume, pages, and DOI from the retrieved
record and include the DOI when one exists. If no record can be retrieved,
do not add the reference; report it to the maintainer instead. Cite a work
only for a claim that its retrieved abstract or text supports.
