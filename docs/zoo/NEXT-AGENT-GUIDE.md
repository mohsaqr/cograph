# Zoo implementation and verification: next-agent guide

**Update 2026-11-25: batches 52 (improved neighbors' k-core, `ink`) and 53
(Friedkin's total and mediative effects centrality, `tec` and `mec`) are
54 (`x_nonbacktracking`), 55 (`con`, `emi`, `nwrank`,
`biased_random_walk`), 56 (`dst`, `kdec`, `counting_betweenness`), 57
(`gin`, `icentr`, `gli`; `inf` was removed on 2026-11-26 and its label mapped to `beta_measure`), 58 (`niem`, `iksd`,
`density_centrality`, `wksdn`, `mu_pci`) 59 (`all_cycle_betweenness`,
`transportation`, `path_transfer`), 60 (`wfca`), 61 (`lric_max`), 62
(`hybrid`) and 63 (`topsis_re`) are done; the ledger stands at 89
implemented and 71 pending, the catalogue at 225 measures after batch 64 (2026-11-26: `wd`, `ewd`, `mlc`, `spreading_probability`, `profitleader`, `hks`, `niccm`, `correlation_centrality`; ledger 97 implemented, 63 pending). Batch 65 (2026-11-26, same day) built fifteen more on the owner's decisions: `dsc`, `dsr`, `edsr`, `ksgc`, `lsc`, `classified_neighbors`, `hybrid_degree`, `topsis`, `all_around`, `egm`, `gls`, `ks_if`, `nl`, `improved_entropy`, `multi_evidence`; the ledger now stands at 112 implemented and 48 pending and the catalogue at 240 measures. Each decision is recorded in the note column of the ledger and in the measure's help page. Batches 66 to 69 (2026-11-26) built 34 more measures on the owner's decisions (66: thirteen, k-shell hybrids, MCDE family, LGC, WGravity, AC, WDC/EWDC; 67: eight, from mapping entropy to Ni's improved entropy, with Peng's measure renamed `entropy_influence` and Weighted TOPSIS mapped to `topsis`; 68: nine, PhysarumSpreader to weight neighborhood; 69: `rcfb`, `m_centrality`, `wksd`, `mapping_entropy_betweenness`, with Eigentrust and Seeley's index mapped to `pagerank` (`damping = 1 - a`, `personalized` = the pre-trust; `damping = 1`, where every node has an out-tie and the walk has one aperiodic closed class): an `eigentrust` measure built the same day was removed on the owner's decision because it was `pagerank` to 3e-15), so the ledger stands at 148 implemented and 12 pending and the catalogue at 274 measures. Their audits are in local_testing_and_equivalence/candidate_review54/ and candidate_review57/; PJRW and DFS-Gravity stay BLOCKED because the university network did not open their full texts without a sign-in (candidate_review57/pjrw-fulltext.md, random-walk-based-gravity-dfs-gravity-fulltext.md). The 20 paywalled papers of section 13 were read on 2026-11-26; their audits and the owner decisions they leave are in local_testing_and_equivalence/candidate_review56/ and HANDOFF.md. Section 13 lists the measures audited as ready and not yet
implemented. The 65 rows with an empty ledger note were NOT unresearched: most have a
September audit in `candidate_review40/` (82 files). They were re-audited
from 2026-11-25 in
`local_testing_and_equivalence/candidate_review54/` (six scouts, one
`SUMMARY-groupN.md` each). Read section 12 first: the repository changed between batches 51
and 52 and several instructions below are superseded.**

Snapshot: 2026-09-07, after implementation batch 51 (trust-PageRank),
batch 50 (degree and importance
of lines), batch 49 (immediate effects
centrality), batch 48 (the Lhc index), batch 47
(randomized shortest paths betweenness), batch 46 (hybrid characteristic
centrality, HCC and EHCC), batch 45 (the KED method), batch 44 (local
neighbor contribution, LNC), batch 43 (iterative resource allocation, IRA
and IIRA), batch 42 (neighborhood / neighbor distance centrality), batch 41,
batch 40 and the correlation-report repair.
This is the working guide for continuing the user's Nestimate-style centrality work.
Read the current user instructions first; this document records the completed work
and its constraints.

## 1. Start here: state and scope

**Implementation resumed on 2026-09-07 at the user's request** ("launch opus agents
and chase the list of undone ones, one by one"), after a pause during which the
cross-correlation audit, its interactive-report repair, and documentation were
completed. Work proceeds one implementation batch at a time, in ledger order
(pending rows by descending tau), with research-only source audits for upcoming
candidates prepared in parallel under `candidate_reviewNN/`. The original coverage
objective is incomplete; do not mark it complete.

| Count | Meaning |
|---|---|
| 160 | Original candidate rows; fixed cohort |
| 148 | Candidate labels now implemented/mapped within documented scopes (2026-11-26, after batch 69; 89 on 2026-09-07) |
| 12 | Candidate labels still pending (71 on 2026-09-07) |
| 274 | Total runtime measures, including the pre-existing catalogue (217 on 2026-09-07) |
| 193 | Total Zoo label mappings; a different denominator from the candidate cohort |
| 81 | New runtime measures since the start of batch 12: catalogue 136 → 217 |
| 79 | Those new runtime measures that cover 81 original candidate labels |
| 3 | Additional runtime measures: `expected_force`, `localized_bridging` and `tec` |

The 89 covered labels comprise seven previously mapped candidate rows, one newly
verified mapping of existing `semilocal` to LocalRank, and 81 labels covered by 79
new implementations. `tec` (batch 53) is a further runtime measure whose Zoo label
is outside the cohort, like `expected_force` and `localized_bridging`. BG-index and beta-measure share one implementation, and so do
"Neighbor distance centrality" and "Neighborhood centrality", which the Zoo itself
states are the same definition at two parameter settings. HCC and EHCC come from
one paper but are two separate measures, one per label. The seven
previously mapped labels were length-scaled betweenness, delta-closeness,
egocentric betweenness, delta-betweenness, gravity model, local gravity model and
k-betweenness. The latter three require their recorded parameter configurations.

The original [parameter_candidates.csv](parameter_candidates.csv) must stay intact.
Its SHA256 is:

```text
4006d16ec1d0d40db43aab48cf0301cf2057604ffffff9fbedf4a3ea2173aae2
```

**Do not run `parameter_candidates.R` to refresh progress.** It rediscovers a cohort
from correlations and would change the task's scope. Progress belongs in
[parameter_candidate_status.csv](parameter_candidate_status.csv), generated by
[parameter_status.py](parameter_status.py).

## 2. Documents and evidence to read

Paths in this table are relative to this guide. Shell commands below run from the
repository root, currently `/Users/mohammedsaqr/Documents/Github/cograph`.

| Resource | Purpose |
|---|---|
| [Root HANDOFF.md](../../HANDOFF.md) | Current steering, chronological batch results, source leads and operational history |
| [Candidate ledger](parameter_candidate_status.csv) | Exact label, native measure, call, definition source, verification, valid scope and caveats for every original row |
| [Implementation evidence](PARAMETER-CANDIDATE-EVIDENCE.md) | Detailed numerical acceptance evidence and limitations by batch |
| [Zoo coverage](../CENTRALITY-ZOO-COVERAGE.md) and [lookup](../CENTRALITY-ZOO-LOOKUP.md) | Wider Zoo mappings and calls; correlation suggestions do not establish equivalence |
| [Correlation methods/findings](correlation-audit/README.md) | Complete current benchmark protocol, results, limitations and reproduction |
| [Interactive report](correlation-audit/index.html) | Explore signed correlations, ranges, counts, nearest baselines and Zoo differences |
| [Runtime API](../../R/centrality.R) | Dispatcher, common parameters and public API conventions |
| [Catalogue source](../../vignettes/centrality-catalogue.Rmd) | User-facing definitions and conventions; update alongside implementations |
| [Public tests](../../tests/testthat/) | `test-centrality-batchNN.R` plus broader API/kernel tests |
| [Local verification directory](../../local_testing_and_equivalence/) | Batch reference programs, retained graph fixtures, numerical CSVs and source audits |
| [Relative-entropy source audit](../../local_testing_and_equivalence/batch41/SOURCE_AUDIT.md) | Batch 41 evidence; builds on the `candidate_review40` research lead |
| [DKGM source audit](../../local_testing_and_equivalence/batch40/SOURCE_AUDIT.md) | Batch 40 evidence; supersedes the `candidate_review39` research lead |

`docs/HANDOFF.md` contains older project history; the root handoff and this guide
are the current entry points for Zoo work. Older
[cross-coverage](../CENTRALITY-CROSS-COVERAGE.md) and
[Zoo consistency](../CENTRALITY-ZOO-CONSISTENCY.md) reports are historical
diagnostics. Do not substitute their numbers for the current correlation audit.

Much of `local_testing_and_equivalence/` is ignored by normal repository searches.
Read known paths directly or use `rg --files --hidden --no-ignore` scoped to that
directory. Ignored files can exist locally while being absent from a fresh clone.
Temporary PDFs, screenshots and check directories under `/private/tmp` can also
disappear. An unavailable fixture is missing evidence to recover, not a successful
test. Durable public summaries and the correlation fixtures remain under `docs/zoo`.

## 3. The acceptance standard

The user's principle is that every numerical function should have defensible
equivalence evidence against an independent source. Apply it to a **specific
definition, parameter setting and graph domain**, not just a measure name.

1. **Pin the definition.** Record the paper/version, DOI or stable URL, equation,
   algorithm and relevant pages. State which source was actually read.
2. **Resolve conventions.** Specify graph direction, weights, loops, parallel
   edges, distance orientation, normalization, parameters and undefined cases.
3. **Calculate an independent reference.** Prefer independent algorithms, exact
   small cases, maintained external implementations and published examples.
4. **Test the public function.** Passing an internal kernel alone is insufficient.
5. **Record limitations and failures.** An unresolved disagreement must remain
   visible. It cannot be removed by retuning defaults or silently widening tolerance.

Keep these evidence categories separate:

| Evidence | What it supports | What it does not establish |
|---|---|---|
| Independently coded equation/oracle | Numerical agreement with the stated definition on tested inputs | Original author software parity |
| Exact enumeration, symbolic or high-precision calculation | Independent small-case or numerical-stability checks | Exhaustive correctness on every graph size |
| Published numerical example | Agreement with that example and its precision | Agreement with every published result |
| Pinned author/external implementation | Agreement with that software within the tested domain | Agreement outside its conventions/domain |
| Rank correlation | Similar ordering of nodes on a benchmark | Equal scores, equal definitions or scientific interchangeability |
| API and package checks | Integration and software behavior | Independent mathematical verification |

Do not describe all 191 runtime measures as newly Nestimate-verified. The ledger's
63 covered original labels have their own explicit scopes and evidence. Likewise,
passing the correlation validator verifies the correlations, not all centralities.

## 4. How definitions and references were obtained

Use the Zoo entry and the candidate CSV as discovery aids. Follow their citations
to the original publisher paper, author preprint, institutional repository or
author code. Read complete equations and algorithm context; inspect PDF pages
visually where text extraction can lose subscripts, signs, summation limits,
figures or table alignment. Metadata and abstracts are leads, not formula evidence.

If the original full text is inaccessible, an explicit reproduction in another
research paper can support a narrowly stated implementation. Record both the
original attribution and the reproduction actually inspected. Do not claim to
have read the original or verified its software. This distinction applies, for
example, to the mixed-gravity implementations in batch 39.

For a useful source, preserve a source audit with:

- Stable URL/DOI, title/year/version, accessed material, equations and page numbers.
- PDF hash or author-code commit and version; locally retained locations.
- Exact formula and conventions; disagreements between prose, pseudocode, tables
  and Zoo summaries, with the chosen interpretation explained.
- Whether numeric reference values were printed in the paper or newly calculated
  from a graph shown in it. Newly calculated values are not published numbers.
- Code/data availability findings. A dataset repository is not author-code evidence.

If evidence is insufficient, retain a pending candidate and a concrete research
lead in `candidate_reviewNN/SOURCE_AUDIT.md`. Do not infer a formula or equivalence
from a large Zoo correlation. Do not contact authors or send messages without
explicit user authorization.

## 5. Implementation and independent verification method

When implementation resumes under user direction, first write down the mathematical
contract. Decide explicitly whether a method retains directed arcs or uses a
simple undirected skeleton; whether reciprocal weights sum; whether loops count;
and whether multiedges carry multiplicity. Pin open versus closed neighborhoods,
ordered versus unordered node pairs, endpoint inclusion, original versus updated
degrees, radius centering, and reachable-node versus whole-graph denominators.

Pin the parameter domain, default and interpretation separately from Zoo's
unknown experimental settings. Test raw scores before normalization. State the
normalization rule and behavior with negative scores, isolates, empty graphs,
singletons, disconnected components, zero spectral radius and overflow.

Choose reference algorithms that can fail differently from production code:

| Method family | Independent checks used in this work |
|---|---|
| Paths and betweenness | NetworkX all-shortest-path enumeration, exact integer adjacency powers, explicit path counts and Fraction arithmetic |
| Cores, trusses and cliques | NetworkX core/truss/clique algorithms, exhaustive induced-subset enumeration and small exact combinatorics |
| Gravity and neighborhood sums | Independently calculated degrees/cores and BFS distances; direct versus nested sums; exact rational small cases |
| Spectral measures | NumPy/SciPy eigensystems, shifted power iteration, SymPy characteristic-polynomial root intervals and mpmath projectors/resolvents |
| Markov and random-walk measures | NetworkX PageRank/line graphs, transition-matrix solutions, Markov-chain tree cofactors and explicit first-visit/walk enumeration |
| Resistance/Laplacian methods | Resistance distances, spanning-tree enumeration, grounded minors, Cholesky/inverse/determinant calculations and high precision |
| Entropy and expected force | Explicit infection-event enumeration, exact boundary-edge counts, direct entropy and high-precision near-uniform cases |

A different language alone does not make an oracle independent. Record shared
primitives and supplement them with a structurally different calculation where
possible. Use author implementations unchanged when claiming author parity; pin
their commit, inputs, supported domain and tolerances.

The later batches reuse a retained collection of **5,532 graphs**: all labeled
simple undirected graphs through five vertices, directed graphs through four,
plus six canonical and 260 seeded random fixtures through 50 vertices. Earlier
batches use other collections; read their manifests rather than assuming this
count applies to them. These are cograph verification fixtures, not Zoo's ICON data.

Parameter sweeps include boundary values, ordinary values, fractional radii,
unlimited radii and explicit exceptional domains where relevant. Separate stress
audits exercise high dynamic range, near singularity, periodic chains, tied
eigenspaces, large integer counts and near-uniform entropy. Use exact/high-precision
references to decide whether production or the floating-point reference failed.

For batch 39, scaled error is `abs(got - reference) / max(1, abs(reference))`
per value, with tolerance `1e-11`. Other batches have their own recorded criteria.
Check vector lengths, node order, finite/undefined classifications and expected
errors as well as numeric tolerances. Never present an undefined result as zero
just to make a comparison pass.

Retain the runner, reference, fixtures, seed/permutations, versions, per-configuration
errors and pass flags. Report comparison counts and scalar-value counts separately.
Do not total overlapping audits into a claim about independent samples.

## 6. Additions and where to find their tests

Each batch below has `local_testing_and_equivalence/batchNN/run_equivalence.R`,
`reference.py` and `equivalence.csv`. Its public tests are
`tests/testthat/test-centrality-batchNN.R`. The implementation evidence document
and ledger supply source citations and detailed scope. Later batches also include
`SOURCE_AUDIT.md`, `versions.csv`, `graph_manifest.csv`, published-example audits
and/or stress programs; inspect the directory before choosing commands.

| Batch | Native measures added | Independent runner | Public tests |
|---|---|---|---|
| 12 | `bridging_coefficient`, `godfather`, `mdd`, `support`, `truss` | [Reference audit](../../local_testing_and_equivalence/batch12/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch12.R) |
| 13 | `mcc`, `volume` | [Reference audit](../../local_testing_and_equivalence/batch13/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch13.R) |
| 14 | `diffusion_centrality`, `dynamical_importance` | [Reference audit](../../local_testing_and_equivalence/batch14/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch14.R) |
| 15 | `dynamics_sensitive`, `malatya` | [Reference audit](../../local_testing_and_equivalence/batch15/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch15.R) |
| 16 | `resistance_curvature` | [Reference audit](../../local_testing_and_equivalence/batch16/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch16.R) |
| 17 | `extended_coreness`, `extended_gravity` | [Reference audit](../../local_testing_and_equivalence/batch17/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch17.R) |
| 18 | `cda` | [Reference audit](../../local_testing_and_equivalence/batch18/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch18.R) |
| 19 | `improved_closeness` | [Reference audit](../../local_testing_and_equivalence/batch19/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch19.R) |
| 20 | `exogenous` | [Reference audit](../../local_testing_and_equivalence/batch20/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch20.R) |
| 21 | `global_structure`, `hybrid_global_structure`, `improved_global_structure` | [Reference audit](../../local_testing_and_equivalence/batch21/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch21.R) |
| 22 | `weighted_leaderrank` | [Reference audit](../../local_testing_and_equivalence/batch22/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch22.R) |
| 23 | `adaptive_leaderrank` | [Reference audit](../../local_testing_and_equivalence/batch23/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch23.R) |
| 24 | `graph_regularization` | [Reference audit](../../local_testing_and_equivalence/batch24/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch24.R) |
| 25 | `random_walk_decay` | [Reference audit](../../local_testing_and_equivalence/batch25/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch25.R) |
| 26 | `linerank` | [Reference audit](../../local_testing_and_equivalence/batch26/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch26.R) |
| 27 | `x_degree` | [Reference audit](../../local_testing_and_equivalence/batch27/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch27.R) |
| 28 | `coleman_theil` | [Reference audit](../../local_testing_and_equivalence/batch28/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch28.R) |
| 29 | `bridging_capital` | [Reference audit](../../local_testing_and_equivalence/batch29/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch29.R) |
| 30 | `proximal_betweenness` | [Reference audit](../../local_testing_and_equivalence/batch30/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch30.R) |
| 31 | `expected_force`, `modified_expected_force` | [Reference audit](../../local_testing_and_equivalence/batch31/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch31.R) |
| 32 | `beta_measure` | [Reference audit](../../local_testing_and_equivalence/batch32/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch32.R) |
| 33 | `extended_local_bridging`, `localized_bridging` | [Reference audit](../../local_testing_and_equivalence/batch33/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch33.R) |
| 34 | `ninl` | [Reference audit](../../local_testing_and_equivalence/batch34/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch34.R) |
| 35 | `map_equation` | [Reference audit](../../local_testing_and_equivalence/batch35/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch35.R) |
| 36 | `controlrank` | [Reference audit](../../local_testing_and_equivalence/batch36/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch36.R) |
| 37 | `spectralrank` | [Reference audit](../../local_testing_and_equivalence/batch37/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch37.R) |
| 38 | `mcgm` | [Reference audit](../../local_testing_and_equivalence/batch38/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch38.R) |
| 39 | `extended_mixed_gravity`, `mixed_gravity` | [Reference audit](../../local_testing_and_equivalence/batch39/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch39.R) |
| 40 | `dkgm` | [Reference audit](../../local_testing_and_equivalence/batch40/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch40.R) |
| 41 | `relative_entropy` | [Reference audit](../../local_testing_and_equivalence/batch41/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch41.R) |
| 42 | `neighbor_distance` | [Reference audit](../../local_testing_and_equivalence/batch42/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch42.R) |
| 43 | `ira`, `iira` | [Reference audit](../../local_testing_and_equivalence/batch43/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch43.R) |
| 44 | `lnc` | [Reference audit](../../local_testing_and_equivalence/batch44/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch44.R) |
| 45 | `ked` | [Reference audit](../../local_testing_and_equivalence/batch45/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch45.R) |
| 46 | `hcc`, `ehcc` | [Reference audit](../../local_testing_and_equivalence/batch46/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch46.R) |
| 47 | `rsp_betweenness` | [Reference audit](../../local_testing_and_equivalence/batch47/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch47.R) |
| 48 | `lhc` | [Reference audit](../../local_testing_and_equivalence/batch48/run_equivalence.R) | [API tests](../../tests/testthat/test-centrality-batch48.R) |
| 49 | `iec` | [Reference audit](../../local_testing_and_equivalence/batch49/run_equivalence.R) and [published audit](../../local_testing_and_equivalence/batch49/published_audit.R) | [API tests](../../tests/testthat/test-centrality-batch49.R) |
| 50 | `dil` | [Reference audit](../../local_testing_and_equivalence/batch50/run_equivalence.R) and [published audit](../../local_testing_and_equivalence/batch50/published_audit.R) | [API tests](../../tests/testthat/test-centrality-batch50.R) |
| 51 | `trust_pagerank` | [Reference audit](../../local_testing_and_equivalence/batch51/run_equivalence.R) and [published audit](../../local_testing_and_equivalence/batch51/published_audit.R) | [API tests](../../tests/testthat/test-centrality-batch51.R) |
| 52 | `ink` | [Reference audit](../../local_testing_and_equivalence/batch52/run_equivalence.R); no published audit is possible | [API tests](../../tests/testthat/test-centrality-batch52.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-ink.R) |
| 53 | `tec`, `mec` | [Reference audit](../../local_testing_and_equivalence/batch53/run_equivalence.R); Table 1 in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch53.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-friedkin.R) |
| 54 | `x_nonbacktracking` | [Reference audit](../../local_testing_and_equivalence/batch54/run_equivalence.R); no published value exists | [API tests](../../tests/testthat/test-centrality-batch54.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-x-nonbacktracking.R) |
| 55 | `con`, `emi`, `nwrank`, `biased_random_walk` | [Reference audit](../../local_testing_and_equivalence/batch55/run_equivalence.R); EMI's Fig. 3 in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch55.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-batch55.R) |
| 56 | `dst`, `kdec`, `counting_betweenness` | [Reference audit](../../local_testing_and_equivalence/batch56/run_equivalence.R); KDEC and counting-betweenness prints in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch56.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-batch56.R) |
| 57 | `inf`, `gin`, `icentr`, `gli` | [Reference audit](../../local_testing_and_equivalence/batch57/run_equivalence.R); printed values in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch57.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-batch57.R) |
| 58 | `niem`, `iksd`, `density_centrality`, `wksdn`, `mu_pci` | [Reference audit](../../local_testing_and_equivalence/batch58/run_equivalence.R); NIEM tables and the mu-PCI figure in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch58.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-batch58.R) |
| 59 | `all_cycle_betweenness`, `transportation`, `path_transfer` | [Reference audit](../../local_testing_and_equivalence/batch59/run_equivalence.R), fixtures of at most 8 nodes; printed examples in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch59.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-batch59.R) |
| 60 | `wfca` | [Reference audit](../../local_testing_and_equivalence/batch60/run_equivalence.R), fixtures of at most 10 nodes | [API tests](../../tests/testthat/test-centrality-batch60.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-wfca.R) |
| 61 | `lric_max` | [Reference audit](../../local_testing_and_equivalence/batch61/run_equivalence.R), fixtures of at most 7 nodes; Table 15 in the equivalence tests | [API tests](../../tests/testthat/test-centrality-batch61.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-lric.R) |
| 62 | `hybrid` | none (a composition of rankings; checked against igraph in the equivalence tests) | [API tests](../../tests/testthat/test-centrality-batch62.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-hybrid.R) |
| 63 | `topsis_re` | [Reference audit](../../local_testing_and_equivalence/batch63/run_equivalence.R); no published value exists | [API tests](../../tests/testthat/test-centrality-batch63.R) and [equivalence tests](../../tests/equivalence/test-centrality-zoo-b-topsis-re.R) |

Runtime implementations are in `R/centrality-batchNN.R` and, where present,
`R/kernels-batchNN.R`, integrated through `R/centrality.R`. Update wrapper exports,
roxygen/Rd, metadata, NEWS, catalogue and Zoo mappings together. Do not let a new
name exist only in an internal kernel or in the coverage table.

## 7. Completed testing and important qualifications

The latest implementation batch, 51, completed:

- **244,644 comparisons / 1,312,874 scalar values**, zero failures.
  The 207,630 numerical rows carry 1,275,860 values, of which
  **1,108,061 are defined on both sides**, at a maximum scaled error
  of `3.463896e-14` against tolerance `1e-11`; the 37,014 invariant
  rows record a largest **structural** residual of `6.661338e-16`.
  The two larger invariant residuals, `9.074920e-04` and
  `1.241044e-03`, record the *distance from a rejected reading* on
  purpose and are reported apart. **4,136 of the 5,532 fixtures are
  inside the source's domain, 1,394 outside it**, 2 empty; the NA
  pattern is compared node by node separately from the numbers, and
  the 20,928 undefined-measure warnings were counted rather than
  suppressed.
- **The Zoo cites the wrong paper, which is the batch's headline
  bibliographic finding.** Zoo 2.381 attributes Trust-PageRank to
  Sheng et al., *Physica A* 541:123262 — the global-and-local-
  structure index the Zoo itself lists at 2.149. The real source is a
  different, fully open-access Sheng et al. paper, *Algorithms*
  13(11):280, `doi:10.3390/a13110280`. Correct the ledger reference
  wherever it is repeated.
- **Both published fixtures reproduce, 46 of 47 printed values.**
  Table 3 p. 6's seven similarities all round to their printed two
  decimals, and **its `S_v` column needs a second, separately named
  rule**: the printed value is the sum of the paper's own rounded
  cells, not the rounded sum, and node 5 alone separates the two.
  Table 5 p. 10's karate top ten reproduces in order at all ten
  positions and the kite's up to three exact automorphism-forced
  ties. **The one value that fails is Table 4's karate `<k>`, printed
  4.5888 where 156/34 = 4.588235** — a last-digit slip, named and
  allowed by name rather than rounded away.
- **A ranking fixture is only as strong as its tie handling.** The
  kite's automorphism orbits are computed by exhaustive isomorphism
  search, and 6 of its 10 printed positions turn out to sit inside a
  tie; the karate list's tightest real gap is `2.95556e-05`, at
  positions 8 and 9, between nodes that are *not* in the same orbit.
- **The degenerate class is most of the standard test set, and it
  returns `NA`.** A component with lines but no triangle makes the
  similarity recursion homogeneous, its fixed point zero, and
  equation (2) a `0/0`. Every path, tree, star, even cycle, complete
  bipartite graph and the Petersen graph is in it. The `1/d_j`
  fallback `candidate_review48` recommended was rejected because,
  unlike batches 48 and 50, the quotient is **not** determined by its
  numerator; this follows batch 49. An isolate is not in the class
  and keeps the bare `(1 - alpha)/n`.
- **Three references, all redoing the projection themselves**: pure
  Python over sets with no matrix anywhere (43,776 comparisons), a
  NumPy route that **solves** both fixed points as linear systems on
  the `|E|`-dimensional line space rather than iterating them on
  `n x n` (44,256), and exact `Fraction` arithmetic with a hand-written
  rational Gauss-Jordan whose zero test settles the domain question
  without any tolerance (42,504). The domain decision is checked
  against two further computations of the same set.
- **A stopping rule was fixed rather than a tolerance widened.** The
  similarities on one graph span twenty orders of magnitude, so an
  absolute convergence test stopped six sweeps early on one fixture
  and gave a `1.85e-5` scaled error; both production and the reference
  now test the *relative* change, after which that fixture agrees to
  `2.4e-16`.
- **The source's claim that its decay constant `C` does not affect the
  results is false for the converged recursion**, tested rather than
  repeated: `C` from 1 to 0.5 moves the karate club's similarity
  ratios by up to 0.141.
- **122 public-test expectations** passed with zero warnings. The broad
  `^centrality|^kernels|coverage-centrality` run had **4,713 passes, no
  failures and 21 warnings** — the same 21 batches 41-50 recorded, all
  from `test-centrality.R:595`, so batch 51 adds none; the +124 over
  batch 50's 4,589 is the 122 new expectations plus the 2 that
  `test-centrality-metadata.R:135` adds for a costly measure.
  Catalogue count **191**.

Batch 50 completed:

- **126,967 comparisons / 760,577 scalar values**, zero failures. The
  99,304 numerical rows carry 732,914 values at a maximum scaled error of
  `5.703394e-16` against tolerance `1e-11`; the 27,663 invariant rows
  record a largest **structural** residual of `2.728484e-12`. The one
  larger invariant residual, `0.1666667`, is `lambda_is_not_2p_plus_1`,
  which records the distance from the *wrong* reading on purpose and is
  reported apart rather than folded into a headline. All 5,532 fixtures
  are inside the domain; the measure has no undefined input.
- **All three published fixtures reproduce, 29 printed values, and two of
  the three carry no tolerance at all.** Fig. 1 p. 210 prints
  `I_e45 = 9` and `8/3`; Fig. 2 p. 211 prints four edge importances and
  then `L_v2 = 26/9` and `L_v5 = 52/15` — those eight match as **exact
  fractions**. Table 3 p. 217 prints a value for all 21 ARPA nodes, and
  **the paper's rounding is named rather than absorbed into a
  tolerance**: both sides are exact multiples of `1e-4` and each value
  must match under round-half-away-from-zero or truncation at four
  decimals. All 21 match under rounding, 0 need truncation, 0 match
  neither; largest `|computed - printed|` is `3.3333333e-05`, entirely
  the paper's printing of `23/3` as `7.6667` and its siblings. The
  printed row order is reproduced too.
- **The edge list is the weak step and is corroborated before any score is
  compared.** The 26 lines read off Fig. 6 imply degrees matching
  Table 3's own DC column at all 21 nodes, a fatal precondition of
  `published_audit.R`. The graph carries the triangle `(1, 2, 15)`, found
  by exhaustive triple enumeration, so the fixture exercises `p >= 1`.
- **`lambda = p/2 + 1`, read from a page image.** `pdftotext` renders that
  stacked fraction as `2p + 1` in the original as much as in the Almasi &
  Hu (2019) reproduction. Recomputed this session, the wrong reading gives
  `4/3` on the Fig. 1(b) fixture — **not the `3` the
  `candidate_review49` note asserted**, since `U = 4` does not depend on
  `lambda`. Corrected in `batch50/SOURCE_AUDIT.md`.
- **No Zoo divergence**, which is worth saying because several recent
  batches did find one. Zoo 2.62 transcribes the source correctly and the
  original agrees with the Almasi & Hu reproduction symbol for symbol.
- **The isolated `K2` `0/0` resolves to zero, and this departs from batch
  49 on purpose.** The denominator vanishes only when both degrees are
  one, and there the importance being split is exactly zero, so every
  admissible share gives the same product; the test is taken before the
  division. Batch 49 returned `NA` because *its* closed form returned a
  finite wrong number where the truth was infinite. Batch 48 is the
  precedent followed instead.
- **Four references, three sharing no data structure with production**:
  exact `Fraction` arithmetic over Python **sets** with no matrix at all
  (5,532 comparisons); a NetworkX route accumulating equations (2)-(3)
  one incident line at a time (5,532); a dense NumPy route that **does**
  share production's masked `A@A` triangle census and is named as such
  rather than counted as independent (5,532); and exact `Fraction` again
  with `p` by **exhaustive enumeration of every node triple** (5,472).
  All four project the raw fixture themselves.
- **178 public-test expectations** passed with zero warnings. The broad
  `^centrality|^kernels|coverage-centrality` run had **4,589 passes, no
  failures and 21 warnings** — the same 21 batches 41-49 recorded, all
  from `test-centrality.R:595`, so batch 50 adds none. Catalogue count
  **190**.

Batch 49 completed:

- **65,499 comparisons / 245,582 scalar values**, zero failures. The
  35,829 numerical rows carry 215,912 values at a maximum scaled error of
  `8.136369e-15` against tolerance `1e-11`; the 29,670 invariant rows
  record a largest residual of `1.705303e-13`.
- **The only candidate in the cohort so far with a complete published
  table, and all 105 printed values reproduce.** Friedkin's Table 1,
  pages 1492-1494, prints IEC to three decimals for every node of all 21
  connected non-isomorphic five-node graphs. `published_audit.R`
  enumerates all 728 labelled connected five-node graphs, reduces them to
  exactly 21 isomorphism classes, and recovers each printed row's node
  labelling by requiring BOTH the TEC and the IEC column to match node by
  node - the paper's tiny line drawings are not readable at 130 dpi. All
  21 rows matched exactly one class each and the matching is a bijection.
  **The paper's rounding is handled explicitly, not by a tolerance**: both
  sides are exact multiples of 0.001 and each value must match under
  round-half-away-from-zero or truncation at three decimals. IEC: 103
  round, 2 truncation, 0 neither - the two being the exact halfway
  `0.1875` printed as `.187` at network 16. TEC reproduces 105/105 as
  well, 102 round and 3 truncation.
- **Four references, one of which forms neither the eigenvector nor the
  fundamental matrix.** The closed form in NumPy with a SciPy
  eigendecomposition and an explicit inverse (2,511 comparisons); a
  first-step route solving `m_ij = 1 + sum_{k != j} w_ik m_kj` one target
  at a time, which never touches `c`, `Z`, `W^inf` or equation (11)
  (2,511); exact `Fraction` arithmetic with a hand-written rational
  Gauss-Jordan and no floating point anywhere (2,420 on `n <= 8`); and
  mpmath at 60 digits (2,459 on `n <= 12`, plus the 12 largest strongly
  connected fixtures at `n = 40..50`, largest scaled error
  `4.163336e-17`). The stationary vector is additionally checked against
  the **Markov chain tree theorem** as an exact rational cofactor.
- **Reducible input is refused, and this departs from batch 47 on
  purpose.** Batch 47 could mask by reachability because its source states
  a zero rule for an unreachable pair; this source states none. The
  decisive point is that equation (11) does not announce the failure - a
  cross-class pair has `z_ij = 0` and the formula returns the finite
  `z_jj / c_j` where the true mean first passage time is infinite. `iec`
  tests irreducibility by boolean closure before any solve and returns
  `NA` everywhere with a `cograph_undefined_measure` warning. 2,511 of
  the 5,532 fixtures are inside the domain; all 3,021 outside it are
  checked to be `NA` rather than a number, and the 6,043 warnings were
  counted rather than suppressed.
- **A ledger error was corrected rather than inherited.** The cohort row
  had recorded since `candidate_review32` that `markov` was IEC up to an
  `N` versus `N-1` numerator. `markov` also omits the mandated `a_ii = 1`
  self-loop, so the two differ in rank order on 2 of the 21 five-node
  graphs and the within-graph spread of `iec/markov` reaches 0.096.
  `markov` was deliberately left unchanged; `iec` ships separately.
- **88 public-test expectations** passed with zero warnings. Catalogue
  count **189**.

Batch 48 completed:

- **436,150 comparisons / 1,680,683 scalar values**, zero failures,
  maximum scaled error `9.632896e-16` at `1e-11`. `lhc` was crossed over
  five `lhc_radius` settings — 1, the source's default 2, the 3 its sweep
  also calls optimal, an intermediate 5, and 60, far above every fixture's
  diameter — on all 5,532 fixtures, against three references sharing no
  more than the notion of a hop distance with production: a dense NumPy
  route reading triangles off the diagonal of `A@A@A` with SciPy
  shortest paths (27,660 comparisons), a **definitional route using no
  matrix of any kind**, taking triangles from `networkx.triangles`,
  distances from a BFS per source and accumulating equations (1) and (2)
  by explicit loops over `Phi(v)` and `tau(v)` (27,660), and an **exact
  `Fraction` route with no floating point anywhere** that counts
  triangles by exhaustive enumeration of every node triple (26,700 on the
  `n <= 8` part). The kernel's `degree`, `NTS`, `TP`, `C`, `TNTS` and
  distinct-triangle columns were each checked separately at 27,660
  comparisons; wrapper, `normalized = TRUE`, node-permutation and
  input-projection checks ran at every setting.
- **The paper prints no numerical example, and that is stated rather than
  worked around**: no toy graph and no per-node score table anywhere —
  Table 1 is network statistics and Figures 1-7 are aggregate SIR, CCDF
  and Kendall plots. There is therefore **no `published_audit.R` for this
  batch**. Four hand-derived closed forms replace it: a star with `m`
  leaves scores `m(m + (m-1)/4)` at the centre and `m` at each leaf; `K_n`
  scores `(n-1)^3 (n+1) / n`; a triangle-free ring `C_n` with
  `n > 2 * radius` scores `2 sum_{d} 4/d^2`; and the path 1-2-3 scores
  2, 4.5, 2.
- **The denominator is the paper's `TNTS`, not the Zoo's `Delta`.** The
  source writes that "the total number of triangle structure exists in the
  network are `1/3 * TNTS`", so `TNTS = 3 Delta` and the share sums to
  one. Zoo 2.221 names the denominator "the total number of triangular
  structures", three times too small: 125.45 against the paper's 100.15 at
  node 1 of the Krackhardt kite. **The `1/3` was read off a 400 dpi crop**,
  because `pdftotext` mangles the stacked fraction into `13 * TNTS`.
- **Triangle-free graphs are an explicit cograph decision.** `TNTS = 0` on
  every tree, star, path, even cycle and bipartite graph, making `TP` a
  `0/0` everywhere. `TNTS` vanishes exactly when every numerator does, so
  `TP` is written as zero and the index reduces to the pure
  degree-over-squared-distance sum — a tested, documented branch taken
  before any division, not a silent zero.
- **Raw scores are not component-local**, because `TNTS` is global: a
  disjoint triangle moves every score on the kite while a disjoint isolate
  or edge moves none. Both directions are asserted.
- **A real failure was fixed structurally, not by widening a tolerance.**
  The first sweep applied the ring closed form at `n = 3` and failed at
  scaled error `0.3333333`. `C_3` is `K_3`: not triangle-free, and it
  follows the complete-graph form `32/3` rather than the ring form `8`.
  Production was right and the harness precondition was wrong; the
  boundary is now asserted explicitly in both the reference and the public
  test.
- **166 public-test expectations** passed with zero warnings. The broad
  `^centrality|^kernels|coverage-centrality` run had **4,321 passes, no
  failures and 21 warnings** — the same 21 batches 41-47 recorded,
  all from `test-centrality.R:595`, so batch 48 adds none. Catalogue count
  **188**.

Batch 47 completed:

- **665,043 comparisons / 2,112,605 scalar values**, zero failures,
  maximum scaled error `3.732237e-12` at `1e-11`. `rsp_betweenness` was
  crossed over four `rsp_beta` settings — 0.01, 0.1, 1 and 3 — on the
  binary skeleton of all 5,532 fixtures, and over two `rsp_beta` settings
  by both `rsp_cost` conventions on a weighted projection of each, against
  four references sharing none of production's masked triple product, its
  solve-against-identity or its repeated-squaring closure: equation (15)
  in float64 NumPy through an explicit `numpy.linalg.inv` with NetworkX
  reachability (44,256 comparisons), the **definitional double sum** of
  equations (8) and (14) accumulated pair by pair in an explicit `O(n^3)`
  Python loop with no matrix product anywhere (44,256), the same double
  sum over a fundamental matrix built as a truncated Neumann series with
  **no inverse and no solve at all** (42,304), and equation (15) again in
  mpmath at 60 decimal digits with mpmath's own Gauss-Jordan inverse
  (42,304). Component locality, zero-out-degree-scores-zero, the vanishing
  of the `i = t` terms and two independent reachability closures each
  contributed 44,256 checks; wrapper, `normalized = TRUE`,
  node-permutation and input-projection checks ran at every setting; six
  out-of-domain `rsp_beta` values, an unknown `rsp_cost`, a negative
  weight and a non-finite weight all raise.
- **`NetworkToolbox::rspbc` 1.4.4 was run this session**: 5,022 strongly
  connected fixture-settings, **24,740 values, all 24,740 agreeing**
  after undoing that function's round-to-integer and
  shift-so-the-minimum-is-one. On the Krackhardt kite, raw
  `143.560136, …, 47.033700` at `beta = 0.01` recovers its
  `98 98 62 170 62 140 140 78 46 1`, and raw `15.295549, …, 10.201270`
  at `beta = 1` recovers its `6 6 3 13 3 21 21 30 18 1`.
- **110 public-test expectations** passed with zero warnings. The broad
  `^centrality|^kernels|coverage-centrality` run had **4,155 passes, no
  failures and 21 warnings** — the same 21 batches 41-46 recorded, all
  from `test-centrality.R:595`, so batch 47 adds none. Catalogue count
  **187**.
- **The published closed form is defined only on a strongly connected
  graph, and the source itself resolves the rest.** Equation (15) divides
  by every entry of `Z` and Algorithm 1's Input demands strong
  connectivity, but the text below equation (9) states that an
  unreachable pair contributes zero. cograph masks equation (15) by
  reachability, which reduces to equation (15) exactly on a strongly
  connected graph — asserted in the public tests against equation (15)
  written out verbatim with no mask. The mask must reach **both** halves
  of the term; `NetworkToolbox::rspbc` masks only the reciprocal, which
  is the sole reason the two part company on a disconnected graph.
- **A numerical finding, recorded rather than tuned away.** The first
  full sweep failed permutation invariance on exactly one fixture — a
  35-node sparse directed weighted graph — at scaled error
  `4.768122e-11`. A LAPACK solve on a reducible system leaves roundoff of
  either sign of order `1e-16` where `Z` is structurally exactly zero,
  and the reciprocals (up to about 2,450 on that fixture) amplify it;
  the pattern depends on the pivoting and hence on the **node order**.
  Imposing the known structure exactly drops the error to `9.1e-14` and
  makes `Z` nonnegative as theory requires. The lesson generalises: for
  any measure that takes reciprocals of a fundamental matrix, take the
  support structurally and impose it, never read it off `> 0`.
- **There is no `published_audit.R` for this batch, and that is stated
  rather than worked around**: the paper prints no per-node score table
  on a small graph. The paper-facing check is its printed page 9 limit
  claim instead — an undirected network's score becomes proportional to
  degree as `beta -> 0+` — which holds and does so at first order in
  `beta`, the spread of `score / degree` dividing by ten per decade below
  `beta = 1e-3`. Recorded in `batch47/beta_limit.csv`.
- Three hand-derived closed forms replace the missing published table: a
  single undirected edge scores exactly 1 at every `beta`, a directed
  `n`-cycle scores `n(n-1)/2` at every `beta` (the `beta` dependence
  cancels exactly), and a complete graph matches a Sherman-Morrison
  derivation.
- `rsp_beta` defaults to 0.01, which is `NetworkToolbox`'s recommendation
  and **not** the paper's — the paper fixes none. That is said on the
  help page, in the vignette, in `NEWS.md` and in the ledger note rather
  than passed off as the source's number. It sits near the random-walk
  end, so the default reading is close to degree on an undirected graph.
- `rsp_cost` exposes a choice the source leaves free (Algorithm 1 takes
  `C` as an input): `"inverse"` (`C = 1/w`, the CRAN convention) by
  default or `"weight"` (`C = w`). The two coincide on a binary graph,
  which is checked on every fixture.
- The authors' MATLAB at `github.com/ikivimak/RSP-betweenness`, named in
  the paper's Materials section, was **not fetched**, so no author-code
  parity is claimed. The paper's OpenStreetMap and Wikipedia experiments
  and its Figure 1 heat plots were not reproduced. The correlation audit
  was not rerun, so `rsp_betweenness` is absent from it, and package
  build / `R CMD check` were not rerun for this batch.
- The sibling Zoo label 2.325 "RSP net betweenness" is equation (16) of
  the same paper and is **not** covered; it remains a pending row.

The previous implementation batch, 46, completed:

- **773,147 comparisons / 2,615,082 scalar values**, zero failures,
  maximum scaled error `4.440892e-16` at `1e-11`. `hcc` and `ehcc`
  crossed five `hcc_delta` settings — 0, 1/4, 1/2, 3/4 and 1, every one
  dyadic so that the exact-rational reference uses the same number
  production multiplied by — on all 5,532 fixtures, against four
  references that share none of production's incrementally updated
  residual-degree vector, its dense float64 round evaluation or its
  tolerance-based minimum set: a NetworkX induced-subgraph rebuild every
  round with exact `Fraction` extended degrees, a repeated-minimum
  extraction over rational-keyed buckets with in-place residual
  decrements and two-hop rebucketing, the same peel decided at 60 digits,
  and EHCC as an exact object-dtype `(A + I)` product. Wrapper,
  `normalized = TRUE`, node-permutation and input-projection checks run
  at every setting.
- **27,660 removal-set agreements across the three peel routes**, the
  direct test of production's floating-point tie tolerance against exact
  rational minima, plus 27,660 each of the extended-degree identity,
  position-index completeness, zero-extended-degree-iff-isolate,
  isolate-leaves-first, `HCC` in `[0, 2]`, uniform closed form, q-star
  closed form and degree agreement, and 26,370 brute-force ordered-walk
  extended degrees on the 5,274 fixtures through five vertices; all pass.
  Seven out-of-domain `hcc_delta` values raise.
- `published_audit.R` checks **111 values, 0 failures, 86 printed in the
  paper, of which 85 reproduce**. **One printed value does not
  reproduce**: table 3 prints `EHCC(g) = 10.01` where the exact `661/66`
  is 10.0151515 and rounds to 10.02. That cell is the truncation, but six
  other printed cells need rounding, so no single convention fits all
  twenty. The disagreement is kept visible in the audit, the tests, the
  ledger note and the help pages.
- **267 public-test expectations** passed. The broad
  `^centrality|^kernels|coverage-centrality` run had **4,043 passes**, no
  failures and 21 warnings — the same count batches 41-45 recorded, so
  batch 46 adds none. Catalogue count 186.
- **The paper's printed step 3 is a typo and cograph implements the
  correction its own tables require.** It reads `arg max` where the same
  sentence says "the set of minimum nodes" and table 2 is headed "Minimum
  extended degree" with the increasing values 2, 2.5, 3, 4.5, 5, 6. The
  literal maximum peel deletes `{e, g}` first and finishes in four rounds.
- **Two prose claims of the research note
  `candidate_review40/hybrid-characteristic-centrality.md` are wrong** and
  are corrected in `batch46/SOURCE_AUDIT.md`: not all twenty printed
  table 3 values reproduce (nineteen do), and the Zoo's k-shell
  description differs from E-shell on figure 1 only under an integer
  level grid — under a distinct-value grid it coincides there, and the
  four-node path is what actually separates the two procedures. The
  note's formula, conventions and figure 1 edge transcription are
  confirmed. Again: recompute a research note's *claims*, not just its
  *numbers*.
- **A reference bug was found by the sweep and recorded, not hidden.**
  The first `reference.py` asserted the two-round q-star closed form for
  every `delta`; at `delta = 0` a star is uniform in extended degree and
  peels in one round. It failed on 148 fixture-settings, all at
  `delta = 0`; `reference.py` and the public star test were corrected and
  production was never involved.
- `hcc_delta` is confined to the source's stated `[0, 1]` rather than
  extended to `[0, Inf)`: at `delta = 2` the fixture `K4 + K1` has
  extended degrees `-3,-3,-3,-3,0`, so equation (4) would divide by zero
  with negative numerators.
- The correlation audit was **not** rerun, so `hcc` and `ehcc` are absent
  from it. Package build and `R CMD check` were not rerun for this batch.

The previous implementation batch, 45, completed:

- **105,895 comparisons / 353,326 scalar values**, zero failures, maximum
  scaled error `1.755829e-15` at `1e-11`. `ked` is parameter-free — the
  paper's equation (6) is a bare product and the Zoo's `alpha`/`beta`
  appear nowhere in it — so there is no parameter grid; the crossing is
  over the input projections instead (wrapper, `normalized = TRUE`, node
  permutation, and a weighted, self-looped, `mode = "in"`, `cutoff = 1`,
  `invert_weights = TRUE` projection) on all 5,532 fixtures, against five
  references that share neither production's identity
  `h_i = log(K_i) - (1/K_i) sum_j k_j log(k_j)` nor its dense float64
  matrix-vector products: exact `Fraction` neighbour probabilities with
  equation (1) accumulated one neighbour at a time at 60 digits, the same
  terms in float64 summed by `math.fsum`, a `Counter`-bucketed traversal
  summing once per distinct neighbour degree, the whole ratio taken in
  base ten, and `exp(K/N)` split as `exp(q) exp(r/N)` at the exact
  integer quotient and remainder.
- **5,532 cluster-degree identity checks**, **5,532 unit-interval checks**
  on `H` (including that `H = 1` exactly when the neighbour degrees are
  equal), **5,532 entropy base-invariance checks**, **5,532
  zero-iff-isolate classifications**, **5,532 degree-agreement checks**,
  **5,532 star closed-form flags**, **5,532 regular closed-form flags** of
  which 1,053 fixtures are regular and compared value by value, and
  **5,274 brute-force cluster-degree comparisons** through five vertices;
  all pass.
- `published_audit.R` checks **36 values, 0 failures, 5 of them printed in
  the paper**. The paper prints only two numerical scores — 25.9187 and
  19.2212 for the red nodes of its figure 1 — and both reproduce to all
  four printed decimals, along with the figure 1 caption's three
  structural claims.
- **107 public-test expectations** passed. Catalogue count 184.
- **The Centrality Zoo entry for this measure is wrong and was not
  implemented.** Zoo 2.215 drops the `1 +` from `E_i`, divides `K_i` by
  `max_l K_l` instead of by `N`, and invents tunable exponents it
  attributes to Chen et al. That reading gives 13.5914 and 6.5672 on the
  paper's own example. cograph implements the paper.
- **The paper's own stated range `1 <= D_i <= e` is false in general.** It
  needs `K_i <= N`, which holds on only 1,598 of the 5,532 fixtures.
  cograph implements the formula, not the range claim — and that range
  sentence is the likely origin of the Zoo's substituted denominator.
- **One prose claim of the research note `candidate_review40/ked-method.md`
  is wrong and is corrected in `batch45/SOURCE_AUDIT.md`**: the logarithm
  base is *not* pinned by the printed values, because equation (2) divides
  the entropy by its own maximum in the same base and the base cancels. A
  full base-ten reading gives identical scores, asserted to 1e-50 on every
  fixture. The note's substantive findings — the `1 +` and the `N` — are
  confirmed. Again: treat a research note's *numbers* as leads and
  recompute its *claims*.
- The source's directed out-degree variant (its equation 3) is **not**
  implemented; a directed input is symmetrised.
- Package build and `R CMD check` were not rerun for this batch.

The previous implementation batch, 44, completed:

- **83,767 comparisons / 289,832 scalar values**, zero failures, maximum
  scaled error `1.6468e-15` at `1e-11`. `lnc` is parameter-free, so there is
  no parameter grid; the crossing is over the input projections instead
  (wrapper, `normalized = TRUE`, node permutation, and a weighted,
  self-looped, `mode = "in"`, `cutoff = 1`, `invert_weights = TRUE`
  projection) on all 5,532 fixtures, against five references that share none
  of production's `A %*% rowSums(A)` with a float64 `^`: exact `Fraction`
  sums over NetworkX adjacency lists with no matrix at all, the cluster
  degree as the row sums of an exact object-dtype integer `A^2` (rebuilt by
  a pure-Python triple loop through six vertices and compared), the binomial
  factor expanded as an alternating exact-rational sum with the cluster
  degree from explicit ordered length-two walk enumeration, `mpmath` at 60
  digits, and a separately formed exact `ownCon`/`neiCon` split.
- **5,532 cluster-degree identity checks**, **5,532 zero-iff-isolate
  classifications**, **5,532 degree-agreement checks**, **5,532 own/neiCon
  split-agreement checks** (the two literal splits of the paper's equations
  give the same product), **5,532 regular-graph closed-form flags** of which
  1,053 fixtures are regular and compared value by value, and **5,274
  brute-force cluster-degree comparisons** through five vertices; all pass.
- `published_audit.R` checks **91 values, 0 failures, 32 of them printed in
  the paper**, including all eleven printed Table 1 influences, the printed
  ranking, and the three printed `v5` intermediates `D = 12`,
  `ownCon = 1.6875`, `neiCon = 19.2`.
- **81 public-test expectations** passed. The broad centrality/kernel
  regression run had **3,669 passes**, no failures/errors and 21 warnings —
  the same warning count batches 41, 42 and 43 recorded, so batch 44 adds
  none to that filter. Catalogue count 183.
- **The Centrality Zoo entry for this measure is wrong and was not
  implemented.** Zoo 2.238 replaces the focal node's contribution
  probability with each neighbour's and the binomial count with the two-hop
  neighbourhood size; it reproduces none of the eleven printed values and
  inverts the paper's headline ranking. cograph implements the paper.
- **Two prose claims of the research note `candidate_review40/local-neighbor-contribution.md`
  are wrong and are corrected in `batch44/SOURCE_AUDIT.md`**: the Zoo
  reading does *not* lift `v6`/`v7` above `v9` (it lifts `v9` above `v1`),
  and the two-hop sizes are not `4, 6, 6, 8` by degree. The note's formula,
  conventions and Zoo value column are reproduced exactly; only its
  conclusions from them were checked and found wanting. Treat a research
  note's *numbers* as leads and recompute its *claims*.
- Package build and `R CMD check` were not rerun for this batch.

The implementation batch before that, 43, completed:

- **548,075 comparisons / 1,989,981 scalar values**, zero failures, maximum
  scaled error `1.290616e-13` and maximum relative error `1.290616e-13` at
  `1e-11`. `ira` crossed six mass/exponent settings and `iira` eight
  mass/rate/step settings on all 5,532 fixtures against six references,
  none of them production's dense float64 push with a literal difference
  test: exact `Fraction` adjacency-list propagation whose stop rule is an
  exact rational comparison, exact binary exponentiation of `A`, a
  per-component `eigh` of the symmetrised matrix with the stopping index
  taken from the closed form of `I(t+1) - I(t)` and unit-modulus
  eigenvalues snapped to the structural `+1`/`-1`, the exact closed-form
  `+1` and `-1` spectral projections from a bipartition, `mpmath` at 60
  digits and NumPy 80-bit extended precision. Both error metrics are
  required because IIRA's raw values are of order `1e-20` to `1e-40`.
- **33,192 exact column-stochasticity checks**, **44,256 sub-stochastic
  column checks**, **33,192 convergence-classification checks** comparing
  production's captured `cograph_no_converge` warning against the
  reference's own stop, and **33,192 structural bipartite-prediction
  checks**; all pass. **585 of the 5,532 fixtures do not settle** at the
  default configuration, which is a property of the published method.
- `published_audit.R` checks **185 values, 0 failures, 134 of them printed
  in a paper**, including all 25 printed entries of Ren's equation 4, all
  20 printed table 1 values, all 25 printed entries of Zhong's equation 5
  at the paper's own truncation, and all five printed `I(50)` values.
- **163 public-test expectations** passed. The broad centrality/kernel
  regression run had **3,588 passes**, no failures/errors and 21 warnings,
  the same count batch 41 and 42 recorded, so batch 43 adds none to that
  filter. Catalogue count 182.
- Two ledger rows moved. `ira` warns rather than silently reporting an
  iterate as an equilibrium, so `type = "all"` now raises
  `cograph_no_converge` on any bipartite graph whose two vertex classes
  differ in size — a common shape, including most trees and every star.
- Package build and `R CMD check` were not rerun for this batch.

The previous implementation batch, 42, completed:

- **942,234 comparisons / 4,347,880 scalar values**, zero failures, maximum
  scaled error `6.661338e-16` at `1e-11`. `neighbor_distance` crossed 30
  order/decay/benchmark configurations on all 5,532 fixtures against four
  references that share none of production's algebra: pure-Python dictionary
  propagation keyed by the last traversed directed edge, depth-first
  enumeration of every individual non-backtracking walk, brute-force
  enumeration of all walks with the backtracking ones filtered out, and a dense
  Hashimoto edge matrix in NumPy object integers, all in exact `Fraction`
  arithmetic, plus a `math.fsum` floating-point route.
- The production recursion `S_k = A S_{k-1} - (D - I) S_{k-2}` was derived
  analytically and then checked against brute-force walk enumeration on **every
  labeled simple undirected graph through five vertices at k = 1..6, 6,594
  matrix comparisons, zero mismatches**.
- **No published numerical fixture exists**: the paper prints no table of node
  scores. `published_audit.R` checks **5 printed statements, 0 failures**, and
  reproduces the 12 research-session worked values to `1.261617e-16`. Every
  number reported for this batch was computed in this session.
- **152 public-test expectations** passed. The broad centrality/kernel
  regression run had **3,425 passes**, no failures/errors and the same 21
  warnings batch 41 recorded, so batch 42 adds none. Catalogue count 180.
- Two ledger rows moved, not one: the Zoo itself states that 2.279 neighbor
  distance centrality is 2.280 neighborhood centrality at theta = degree,
  n = 2, a = 0.2. Both labels map to the one implementation.
- Package build and `R CMD check` were not rerun for this batch.

The previous implementation batch, 41, completed:

- **299,324 comparisons / 1,081,324 scalar values**, zero failures, maximum
  scaled error `1.554312e-15` at `1e-11`. `relative_entropy` crossed eight
  index-set and direction configurations on all 5,532 fixtures against
  independently written NetworkX BFS-layer shortest-path counts combined
  through the `sigma_ji * sigma_ik` pair identity, exact `Fraction` nested-sum
  constraints, node-deletion `connected_components`, and three separate roots
  of the exact rational product.
- **44,256 undefined classifications agree**, one per graph and configuration.
  1,015 of 5,532 graphs are undefined for every configuration containing
  betweenness, 12 for closeness alone and 2 for each destructiveness-only
  configuration. No undefined case is presented as zero on either side.
- **60 printed Table 1 and Table 3 index entries** reproduce exactly at the
  printed precision. The **30 printed Table 2** integrated values differ by up
  to `3.569423e-05` from the exact graph, and reproduce to `4.774394e-07` when
  recomputed from the paper's own rounded columns, which is what the paper
  itself did. Both gaps are reported and asserted.
- **73 public-test expectations** passed. The broad centrality/kernel
  regression run had **3,273 passes**, no failures/errors and 21 warnings: the
  20 pre-existing ones plus the new `cograph_undefined_measure` warning that
  `centrality(K3, type = "all")` now legitimately raises. The complete suite:
  **23,773 passes**, zero failures, 201 warnings, 42 existing skips. Package
  build and `R CMD check` were not rerun.
- Batch 41 also changed `centrality()` itself: `.cg_tier_guard()` turns a
  `cograph_undefined_index` condition into a warning and an `NA` column when a
  *tier* supplied the measure, while an explicitly named measure still raises.
  Without it, `relative_entropy` joining `type = "all"` made that call fail on
  any complete graph and broke two existing tests.

The previous implementation batch, 40, completed:

- **257,700 comparisons / 1,194,530 scalar values**, zero failures, maximum
  scaled error `7.7715611723761007e-16` at `1e-11`. `dkgm` crossed nine radius
  settings on all 5,532 fixtures against an independently written NetworkX
  node-deletion peeling loop, BFS distances, exact `Fraction` sums and, on
  small graphs, exhaustive subset cores with integer-power distances.
- **46 published entries** from Li-Huang 2021 Tables 1-5 and the printed
  node-3 worked example reproduce at the paper's printed precision. These are
  numbers printed in the paper, not values newly computed on a published graph.
- **65 public-test expectations** passed. The broad centrality/kernel
  regression run had **3,200 passes**, no failures/errors and 20 existing
  warnings. All 49 ledger calls ran; the catalogue count is 178.

The batch before that, 39, completed:

- **415,824 comparisons / 1,917,190 scalar values**, zero failures, maximum scaled
  error `7.3295206653509e-16` at `1e-11`. Both mixed-gravity measures crossed nine
  radius settings on all 5,532 fixtures, with independent NetworkX and exact checks,
  wrappers, normalization, permutation and projection checks.
- **180 additional raw/normalized values** from independent exact calculations on
  the published nine-node source graph. These were newly computed references,
  not a published MGC/EMGC numerical table.
- **86 public-test expectations** passed. The broad centrality/kernel regression
  run had **3,135 passes**, no failures/errors and 20 existing warnings.
- All 48 ledger calls ran. Catalogue count 177 was checked in standalone and
  installed output. Relevant lint and Rd checks passed; documentation generation
  retained an existing `.cg_adjlist` warning.
- Source build and scoped `--as-cran` check: **zero errors, zero warnings, two
  existing NOTEs** (planning-file/current-time issues). Tests ran separately;
  examples and check-time vignette reruns were skipped. Do not call this an
  unrestricted check of every example. The retained log is
  [batch39/package_check.log](../../local_testing_and_equivalence/batch39/package_check.log).

Important discrepancies remain documented, even where the ledger says implemented:

| Batch | Qualification to preserve |
|---|---|
| 20 | Exogenous centrality matches independent definition calculations; four published Florentine Table 5 mismatches remain unresolved |
| 21 | Improved GSM uses an explicit published reproduction; original full text was not read |
| 22 | Weighted LeaderRank's original initialization mass differs from Zoo's description; raw scaling differs even when normalized outputs agree |
| 24 | GRC's exact definition differs numerically from the author's default 10-term approximation; approximation errors are retained separately |
| 25 | Random walk decay's published Example 3 is inconsistent; other printed examples agree |
| 26 | LineRank has retained literal-pseudocode/convergence discrepancies; inspect its source and convergence audits |
| 31 | Author expected-force parity has a narrower graph domain than cograph's explicit extensions |
| 35 | Map Equation has separate paper and Infomap conventions; default membership is one module, not automatic community optimization |
| 37 | SpectralRank's prior-matrix prose and pseudocode differ; the chosen Perron definition also handles literal-iteration periodicity |
| 38 | MCGM has explicit disconnected-eigenspace and undefined auto-alpha behavior; inspect `undefined.csv` and stress evidence |
| 39 | Original 2018 full equations/software remain unread; radius 3 follows a published reproduction, while radius 1 exposes Zoo's literal neighbor sum |
| 43 | IRA's iteration has no limit at all on a bipartite component whose two vertex classes differ in size, which neither the paper nor Zoo 2.204 mentions; cograph warns `cograph_no_converge` and returns the parity-dependent `I(ira_max_iter)`, and ships no Cesaro-average or eigenvector variant. One printed table 1 entry is reproduced only from the exact steady state: the paper rounds `15/8` up to `1.88` while the iteration approaches from below and returns `1.8749998`, which rounds to `1.87`. The paper's own claim that `I(50) = A^50 I(0)` equals its printed fractions is off by up to `1.86e-7`. Zoo 2.185's IIRA formula pairs the numerator index with the wrong neighbourhood and is stochastic in neither direction despite the entry calling it stochastic; the paper is implemented instead. IIRA's Elsevier version of record was not read, only arXiv v1, and its raw scores from different components are on different exponential scales. Isolates score zero for both, an explicit reading of the sources' empty sum, which breaks IRA's own `sum_i I_i = n` statement. Neither paper's SIR benchmark was reproduced and no author software exists for either |
| 46 | The source's printed step 3 says `arg max` where its own sentence, its prose and its table 2 all require `arg min`; the minimum reading is a documented reconciliation, not author-confirmed. Equation (4) uses the ORIGINAL extended degree and maximum while step 6's peel recomputes on the residual graph; both rival readings were computed and miss printed values. One printed value is NOT reproduced: table 3's `EHCC(g) = 10.01` against the exact `661/66 = 10.0151515`, which rounds to 10.02; that cell is the truncation, but six other printed cells need rounding, so no single convention fits all twenty. `hcc_delta` is confined to the source's `[0, 1]` rather than extended, because a larger delta makes the extended degree negative and equation (4) then divides by a nonpositive maximum. `k^ex_max` and `pos_max` are global, so raw scores are not component-local. The SIR benchmark was not reproduced and no author software exists |
| 49 | Every one of the 105 printed IEC values is reproduced, but the paper uses TWO printing conventions and that is stated rather than absorbed: 103 of 105 need round-half-away-from-zero at three decimals and 2 need truncation (the exact halfway `0.1875` printed `.187` at network 16); the companion TEC column is the same, 102 and 3 (`0.2105263` printed `.210` at network 17). The node labelling of each printed row is RECOVERED by matching both columns, not read off the paper's line drawings, which are illegible at 130 dpi. Reducible input returns `NA` rather than a per-component or masked value: the source states no rule for an unreachable pair, unlike batch 47's, and the closed form silently returns a FINITE wrong number there, so refusing is a cograph decision made against a real failure mode. Weights are dropped by decision, not by the source's silence, because `a_ii = 1` is calibrated against `a_ij = 1`. The MEC (equations 21-23) and TEC (equation 18) sibling labels come from the same paper and are NOT implemented; the MEC pages were not read, nor was the appendix (pp. 1500-1504), although batch 49's kernel already computes TEC as its stationary column. `markov`'s OWN help page is still a one-line description that mentions neither the missing self-loop nor its `n` divisor - the sentence that let the ledger mistake it for IEC; expanding it is recorded as a recommendation and deliberately not acted on in batch 49. No author or third-party software exists, so no parity is claimed |
| 42 | The published Physica A text was not read; only arXiv v1 exists. The Zoo paraphrases equation (1) with distance shells, which is a different measure on any graph with a triangle or a short cycle; cograph implements the paper's non-backtracking walk sums and ships no shell variant, because the shell form appears only in that paraphrase, which also mis-cites reference [235] for the naming. The paper prints no table of node scores, so nothing published could be reproduced and the audit checks printed statements instead. The paper's SIR spreading-performance results and its 2-step saturation effect were not reproduced. No author software exists |
| 41 | Table 2 from the exact Kite graph differs from the printed values by up to 3.6e-5; the paper integrated its own rounded Table 1/3 columns, and recomputing from those reproduces the printed six decimals. Equation (6)'s printed outer limit `j=1..|V|` cannot include `j=i` if Table 1 is to be reproduced; the exclusion is a documented reconciliation, not author-confirmed. Equation (3) closeness is identically zero on a disconnected graph, so the reachable-partner sum is an explicit cograph extension outside the source's connected domain. The ARPA Table 4 closeness column is inconsistent with equation (3) and Fig. 2 was not transcribed, so ARPA is unverified. No author software exists |
| 40 | Algorithm 1's "degree k" contradicts its own "degree > k" stop condition and the Methods "degree <= k"; the at-most reading is a documented reconciliation, not author-confirmed. Isolates land in the one-shell, unlike `coreness`. The global stage denominator makes raw scores depend on disconnected components. The SIR benchmark was not reproduced and no author software was located |

This table is a warning against overclaiming, not a replacement for each ledger
row's `verified_scope` and `note` or its complete source audit.

## 8. Cross-correlation audit and comparisons

**Rerun on 2026-11-26 after batch 69, on the ci VM** (274 measures, 282
configurations, validation passed; an earlier rerun the same day covered
batch 63). The numbers in this section are those of
the batch-39 run; the current ones, and the redundancy findings for the 41
measures added since batch 40 and the 57 of batches 64-69, are at the top of
[correlation-audit/README.md](correlation-audit/README.md). The HTML report,
the heatmap, the browser check and the source hashes were regenerated with
it (`correlation_report.py` needs matplotlib, which only the VM has; send
the audit folder to the VM as a temporary copy, since `fetch` paths are not
uploaded). To rerun: put a runner script in the
repository root that sets `RETICULATE_PYTHON=~/equiv-py/bin/python`, adds
`~/audit-rlib` (holding `igraphdata`) to the library path, sources
`correlation_audit.R` and `correlation_export.R` and runs
`correlation_validate.py` and `correlation_summary.py` with the system
`python3`; `mini-ci -- Rscript <runner>` takes about eight minutes and the
files come back under `~/ci-results/cograph/latest/fetched/`. **Screen a
candidate for redundancy before building it**
(`local_testing_and_equivalence/candidate_review55/prelim_corr.R`).

The audit considers **177 native defaults plus three parameter variants**, yielding
180 configurations. The 48 covered labels map to 47 candidate configurations.
These are the batch-39 snapshot numbers. The correlation audit was **not** rerun
for batch 40, so `dkgm` is absent from it; do not restate these counts as
current catalogue counts.
It uses 19 packaged graphs: karate, kite, UKfaculty, macaque, 12 foodwebs,
Les Miserables, Florentine families and Davis. Sizes after projection are 10–81.
Kite is fictional/illustrative, Les Miserables is literary, and Davis retains its
bipartite affiliation graph. Twelve ecological networks dominate this sample.

All graphs become simple, undirected, unweighted largest connected components.
Community-required measures get saved seeded Louvain memberships; Map Equation
keeps its one-module default. Native parameter defaults are preserved, not tuned
for correlation or solvability. Seeds, exact calls, full API defaults, memberships,
graph hashes and software versions are retained in the audit directory.

Costly measures skip graphs above 40 nodes; individual calls have a 30-second
elapsed limit. Of 3,420 records: 3,039 usable, 240 nonfinite, 54 constant, 75 costly
skips and 12 errors (ten timeouts, two singular alpha/power systems). Eleven
directed-only measures and default Hubbell are unavailable on every graph.
There are 165 native measures usable somewhere. Missing correlations stay missing.

For ranks, divide each score vector by its maximum absolute value and round to
12 decimals. Compute per-network Kendall tau-b and Spearman on finite nonconstant
vectors. Retain raw Kendall and raw-score Pearson as sensitivities. Average
networks equally without pooling nodes; retain pair-specific counts/ranges,
equal-domain means and a no-kite sensitivity. No p-values are claimed.

Complete linkage uses `1 - abs(mean tau)` and at least ten shared networks.
There are 68 native pairs with absolute mean tau at least .99, forming 15 groups
with multiple members under that clustering rule. Of the 68, 57 meet the absolute
threshold on every observed network, 61 retain the mean threshold with equal
domain weights and 66 retain it without kite. **These are not 68 perfect pairs.**

Among the newly added measures, Map Equation has tau +1 with degree, strength
and expected influence 1 on all 19 graphs under the tested default. Bridging
coefficient versus Malatya has tau -1 on all 19: reversed rankings. BG-index and
beta-measure share a configuration. No other new runtime measure has perfect
signed correlation on every shared network with another tested configuration
meeting the minimum-ten-network rule. These statements use the declared rounding
and numerical tolerance, not symbolic proofs. For example, Rhode alpha/power
changes from raw Kendall .687 to rounded 1.000.

Zoo reports a 648-network empirical ICON benchmark. The retained 349-label
`correlation.json.gz` is the reference matrix; its exact graph manifest, per-node
outputs, parameter, sign and tie conventions have not been obtained. The Zoo
comparison/code pages were checked on 2026-09-07; code was described as unreleased.
This is not a direct same-data numerical equivalence comparison.

Across 1,127 candidate-label pairs, signed matrix-entry Pearson is .4464,
Spearman .7793, mean absolute gap .1820. Zoo's retained matrix has no negatives.
Comparing mean absolute native tau against Zoo as a separate sensitivity gives
Pearson .7497, Spearman .8174, mean absolute gap .07136. Do not infer Zoo's sign
convention from that improvement. Different datasets and possible definitions
confound the comparison; matrix entries and alias labels are dependent.

The independent validator checked **241,907 pair observations / 967,628 values**
against SciPy/NumPy: zero failures at `1e-12`, maximum absolute error `4.33e-15`.
Raw R doubles transfer as hexadecimal strings to preserve numerical near-ties.
Graph hashes, score dimensions, eligibility, pair counts and original-cohort hash
are checked too. See [validation.json](correlation-audit/validation.json).

## 9. Reproduction and completion checks

Do not rerun successful long jobs merely to read their results. These commands
are for an intentional verification/reproduction, and some overwrite retained
outputs. Confirm dependencies and graph fixtures first. Run from the repository
root and wait for each dependent process to terminate successfully.

```sh
# Example: batch-specific mathematical reference and public API checks.
Rscript -e 'source("local_testing_and_equivalence/batch39/run_equivalence.R")'
Rscript -e 'source("local_testing_and_equivalence/batch39/source_graph_audit.R")'
Rscript -e 'devtools::test(filter = "^centrality-batch39$")'

# Broad centrality/kernel regression after an implementation change.
Rscript -e 'devtools::test(filter = "^centrality|^kernels|coverage-centrality")'

# Refresh derived coverage only after updating definitions/mappings/evidence.
python3 docs/zoo/zoo_coverage.py
python3 docs/zoo/parameter_status.py

# Full correlation recomputation; does not change any implementation.
Rscript -e 'source("docs/zoo/correlation_audit.R")'
Rscript -e 'source("docs/zoo/correlation_export.R")'

# These three reuse retained public fixtures/results without centrality reruns.
python3 docs/zoo/correlation_validate.py
python3 docs/zoo/correlation_summary.py
python3 docs/zoo/correlation_report.py
```

For a changed implementation, also regenerate roxygen/Rd, run relevant lint and
Rd checks, render and inspect the catalogue, and check installed-package behavior.
The session used CLI build/check because later `devtools::check` subprocesses
failed in this environment. In a separate temporary check directory, replace the
archive version with the actual built version:

```sh
R CMD build /Users/mohammedsaqr/Documents/Github/cograph --no-manual
env _R_CHECK_PACKAGES_USED_IGNORE_UNUSED_IMPORTS_=FALSE \
  _R_CHECK_CRAN_INCOMING_REMOTE_=FALSE _R_CHECK_CRAN_INCOMING_=FALSE \
  _R_CHECK_FORCE_SUGGESTS_=FALSE NOT_CRAN=true \
  R CMD check cograph_2.4.8.tar.gz --as-cran --no-tests --no-examples \
  --no-vignettes --no-manual
```

Tests are separate from that scoped check. Do not run standalone vignette
rendering concurrently with package build/check. Do not edit a running R script;
the established invocation is `Rscript -e 'source("path")'`. A yielded process is
not completion: inspect exit status and the final logs before reporting success.

The old `near_duplicates.R` and Zoo consistency scripts used different handling
of defaults, seeds or exclusions. Do not overwrite their artifacts and present
them as this audit. The public audit's [source hashes](correlation-audit/source_hashes.json)
and [API defaults](correlation-audit/default_parameters.json) pin this snapshot;
refresh provenance deliberately when sources actually change.

## 10. Browser failure and repair

The first report passed a mock DOM/canvas check but was blank in the user's actual
browser. Chrome reproduced `SyntaxError: Identifier 'top' has already been declared`:
the top-level chart variable collided with `window.top`. The report generator now
wraps all chart JavaScript in a strict immediately invoked function.

Actual Chrome then passed 24 scope/statistic/minimum-coverage combinations,
populated canvas-pixel checks, search and hover details. Its screenshot was
visually inspected. Evidence is in
[browser_validation.json](correlation-audit/browser_validation.json), including
the repaired report hash and browser version. A future UI change needs real
browser execution; a Node mock does not model nonconfigurable browser globals.

Sandboxed Chrome initially exited 134. The repair used an approved tool escalation
for a temporary headless browser, and closed only the verification instances.
Do not infer that browser execution is impossible from the old sandbox failure.
Opening the plain local HTML path worked; an attempted `file:` URL with a query
and fragment failed through macOS `open` in this session.

## 11. Next work

The DKGM lead in `candidate_review39/SOURCE_AUDIT.md` is now **closed** by
batch 40. PDF page 2 / Figure 1 was rendered and visually inspected, the edge
list is retained in `batch40/source_graph_edges.csv`, and the shell-removal
ambiguity was reconciled in favour of the at-most-k reading, which is the only
reading consistent with Algorithm 1's own "degree > k" stop condition and the
Methods prose. All printed stages, improved shell indices, DK masses and the
nine DKGM scores reproduce. The `MLIF/Network-Data` repository was not
inspected and is still not author-code evidence; no author software was found.

Research-only source audits for upcoming candidates live in
`local_testing_and_equivalence/candidate_review40/` (one `<slug>.md` per
candidate, PDFs and page renders retained beside them, plus the Zoo's own
encyclopedia `zoo_arxiv_2511.05122.pdf`). Each audit ends with a verdict:
**ready to implement** with a pinned definition, or **blocked** with the exact
missing item. Relative entropy (Chen, Wang and Luo 2016) was the first "ready"
verdict and became batch 41. The
`candidate_review40/hybrid-characteristic-centrality.md` lead is now **closed**
by batch 46, which confirmed its formula, conventions and figure 1 edge
transcription from the PDF renders and corrected two of its prose claims (see
section 7). Any other next candidate starts from
`parameter_candidate_status.csv`, whose `note` column carries the research
state of the rows that remain pending.

For any future candidate, completion means the implementation, independent
reference, domain/exception tests, public API, docs, mappings, ledger, retained
results and required checks all agree. Leave unresolved claims explicit. Update
this guide's snapshot and root handoff; preserve the original 160-row CSV.

The root handoff records a user rule to ask before git commands. Do not run git
as part of routine discovery here. Subagents are authorized for this work since
2026-09-07: one implementation agent at a time (they share `R/centrality.R`,
`R/centrality-metadata.R` and `NEWS.md`), research-only scouts in parallel.
Follow current higher-priority instructions if a later session changes these
operational rules.

## 12. What changed after batch 51 (written 2026-11-25, batch 52)

The sections above describe the repository as of 2026-09-07. These points
replace what they say.

- **Where things run.** Tests, `R CMD check` and lint run on the Mac mini `ci`
  VM through `mini-ci` (`mini-ci test`, `mini-ci check`,
  `mini-ci -- Rscript tests/equivalence/run.R <file-regex>`), not on this Mac.
  The `devtools::test()` and local `R CMD check` commands of section 9 are
  superseded. The batch runner `batchNN/run_equivalence.R` is an audit script
  and still runs locally; it needs
  `reticulate::py_require(c("networkx", "numpy"))` because the system Python
  has no NetworkX.
- **Native kernels.** `centrality()` no longer goes through igraph. A batch
  is two files: `R/kernels-batchNN.R` (the arithmetic, with the source notes)
  and `R/centrality-batchNN.R` (`calculate_*()` and the exported wrapper).
- **Registration points of a new measure.** `R/centrality.R`: the argument in
  both signatures, the pass-through list, the `switch()` arm, `@param` and the
  `\item{}` of the measure list. `R/centrality-metadata.R`: the mode or
  no-mode list. `NAMESPACE`. `tests/equivalence/verify.json`
  (`exports.covered`), or the coverage check of `mini-ci verify` fails.
  `vignettes/centrality-catalogue.Rmd` (one `rec()`), `NEWS.md`,
  `docs/zoo/zoo_coverage.py` (`COVERED`) and `docs/zoo/parameter_status.py`
  (`EVIDENCE`, scope and note).
- **Rd by hand.** Local roxygen2 is 8.1.1 and the repository is on 7.3.3;
  `devtools::document()` rewrites NAMESPACE and many Rd files. Write
  `man/centrality_<name>.Rd` and edit `man/centrality.Rd` by hand, then run
  `tools::checkRd()` on both.
- **Two test files per measure.** `tests/testthat/test-centrality-batchNN.R`
  holds hand-computed values, invariants and classed error paths.
  `tests/equivalence/test-centrality-zoo-b-<name>.R` holds every comparison
  with an outside reference, declared with `expect_reference()`.
- **Owner rule 2026-11-25: the full suite (`mini-ci test`) runs once per
  10-50 measures, not per measure.** Per measure, run its own testthat file
  (through a runner script in the repository root) and its equivalence file.
  Last full run: after `eigentrust` was removed (2026-11-26, batch 69), FAIL 0 |
  WARN 130 | SKIP 9 | PASS 9230, covering batches 60 to 69 (the first attempt
  hit the known PSOCK motif failure). The same day `mini-ci verify` gave
  49,337 comparisons, 1 declared (pre-existing) defect, 0 new failures.
- **Owner rule 2026-11-22: the paper wins** over another package's convention.
- **`zoo_coverage.py` no longer writes the lookup article.** Until 2026-11-25
  it overwrote the hand-written
  `vignettes/articles/centrality-zoo-lookup.Rmd`; that write was removed.
- **INK source.** `candidate_review49/` holds the audit that unblocked INK and
  a second one, `dil-degree-importance-of-lines.md`, already used by batch 50.
  The INK PDF there is a subscription copy: never commit or redistribute it.

### Next candidates

Ledger order, with the state recorded in the `note` column:

1. Done in batch 53: mediative and total effects centrality. Note for
   anyone reusing Table 1: network 6 in `batch49/source_graph_edges.csv` has
   points 3 and 5 exchanged; `batch53/source_graph_edges.csv` is correct.
2. **Mapping entropy betweenness (MEB)**: the published PDF was read; a
   neighbor of zero betweenness gives `log 0`, which the source does not
   handle. Needs an owner decision, not an invented epsilon.
3. Done in batch 54: X-nonbacktracking centrality.
4. **ArticleRank**, **DCC**, **NLC**, **inward accessibility**, **edge
   clustering coefficient centrality**: each has one named open item in its
   note.
5. 19 rows are marked BLOCKED and 4 more (the MCDE family) have their formula
   unread, most for a paywalled original; the DOIs are listed in
   `local_testing_and_equivalence/inbox/README.md`. INK was unblocked by
   opening the article in a browser that carries the owner's university
   library session; the same route may open others.
6. 65 rows have an empty note: no source audit has been done.

## 13. Ready queue after the 2026-11-25 audits

Audits are in `local_testing_and_equivalence/candidate_review54/<slug>.md`,
summaries in `SUMMARY-group0.md` to `SUMMARY-group5.md`. **Scouts name
authors loosely; take every citation from Crossref
(`https://api.crossref.org/works/<doi>`) before writing it into the
package.** Scout reports are claims: re-run the
fixture before trusting it, as was done for batches 55 and 56.

Ready, no decision needed (the eleven the owner asked for on 2026-11-25 are all implemented, batches 57-62; what is left of this table was audited as ready from a reproduction only):

| Measure | Source read | Fixture |
|---|---|---|

Ready once the owner decides one thing:

| Measure | Decision |
|---|---|
| Eigentrust | DECIDED 2026-11-26: mapped to `pagerank` (`damping = 1 - a`, `personalized` = the pre-trust), documented in its help page; no own measure |
| Seeley's index | DECIDED 2026-11-26: mapped to `pagerank` with `damping = 1`, valid where every node has an out-tie and the walk has one aperiodic closed class |
| RCFB | epsilon is only bounded above in the paper; the limit epsilon -> 0 is stable |
| M-centrality | 0/0 in the entropy weights on regular graphs |
| Wksd | no source default for alpha and mu: required arguments or chosen defaults |
| Biased-walk style Monte-Carlo measures (PJRW, DFS-Gravity) | whether a deterministic reading is acceptable, as was done for `biased_random_walk` |
| wkpath, vertex- and edge-disjoint k-path | the sources give no graph invariant; a canonical definition would be cograph's own |
| Mapping entropy betweenness | log 0 for a neighbor of zero betweenness |

Blocked on a paywalled paper, most valuable first (10.1016/j.knosys.2015.03.026 was supplied by the owner on 2026-11-25 and read; on that day the Playwright browser was NOT signed in to the library and the Chrome extension was not connected, so the browser route needs the owner to sign in first, or to drop PDFs in `local_testing_and_equivalence/inbox/`):
10.1016/j.future.2018.11.023 (DSC, DSR, EDSR),
10.1016/j.physleta.2018.05.032 (WD, EWD),
10.1016/j.physa.2015.02.002 (NICCM, NIEM),
10.1016/j.physa.2016.08.041 (MLC, hybrid degree),
10.1016/j.physa.2019.123262 (GLS), 10.1016/j.physa.2016.05.048 (KS-IF),
10.1016/j.physa.2013.12.031 (TOPSIS), 10.1016/j.eswa.2017.10.018 (HKS),
10.1016/j.physa.2016.10.086 (SP), 10.1016/j.ins.2016.08.023 (improved
entropy), 10.1016/j.knosys.2021.107198 (KSGC),
10.1007/s11280-018-0537-6 (ProfitLeader), 10.1016/j.physa.2014.02.032 (LSC),
10.1016/j.amc.2017.10.001 (classified neighbors), 10.1007/s12083-018-0681-x
(NL), 10.1016/j.physa.2012.02.033 (all-around), 10.1016/j.ins.2021.08.026
(EGM), 10.1016/j.chaos.2017.05.040 (NEC), 10.1016/j.physa.2019.121538 (MeC),
10.1088/0031-8949/88/06/065201 (correlation centrality). The ACM paper
10.1145/3660395.3660462 (VMM) is open but blocks non-browser clients.

