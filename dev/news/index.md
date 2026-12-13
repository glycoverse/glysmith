# Changelog

## glysmith (development version)

## glysmith 0.16.0

### Dependencies

- glysmith now requires glyexp 0.21.0 or later and dplyr 1.1.1 or later.
  For plotting steps that use glyvis, install glyvis 0.11.0 or later.
  (#59, \#61)

### Blueprint execution

- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  now runs independent steps in parallel when `workers` is greater than
  one and keeps results in blueprint order. (#57)
- `forge_analysis(workers = "auto")` uses recent step timings and
  available resources to choose between local execution and up to four
  workers, including in a reusable pool. Inspect `result$meta$execution`
  for the decision and estimated savings. (#57)
- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  gains an optional `on_progress` callback that reports each blueprint
  step as it starts and finishes. (#55)
- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  can reuse successful steps from the previous run when you pass the
  same
  [`forge_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md)
  object to `cache`. Edit a plot without refitting the model, and use
  [`clear_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md)
  to release the stored results. (#58)
- [`forge_pool()`](https://glycoverse.github.io/glysmith/dev/reference/forge_pool.md)
  and
  [`close_pool()`](https://glycoverse.github.io/glysmith/dev/reference/forge_pool.md)
  let you reuse local workers across calls to
  [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  with the new `pool` argument. (#57)

### Glycan annotation and processing

- New
  [`step_add_meta_properties()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_meta_properties.md),
  [`step_filter_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_structure.md),
  [`step_annotate_glytoucan()`](https://glycoverse.github.io/glysmith/dev/reference/step_annotate_glytoucan.md)
  and
  [`step_add_site_seq()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_site_seq.md)
  add annotations or select features by a structural pattern. (#59)
- New
  [`step_biosynthesis_network()`](https://glycoverse.github.io/glysmith/dev/reference/step_biosynthesis_network.md)
  builds one directed graph across all input glycans, with tables for
  targets, intermediates, reactions and input features. (#59)
- New
  [`step_enhance_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_enhance_structure.md)
  and
  [`step_enhance_composition()`](https://glycoverse.github.io/glysmith/dev/reference/step_enhance_composition.md)
  record database candidates and keep unmatched annotations. Use
  `glycan_type` in
  [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md)
  to override the experiment’s type filter. (#59)
- `step_impute(method = "dreamai")` uses glyclean’s DreamAI interface
  when the separate backend is already installed. (#59)
- New
  [`step_pseudo_glycome()`](https://glycoverse.github.io/glysmith/dev/reference/step_pseudo_glycome.md)
  aggregates glycopeptide measurements into a glycome. New
  [`step_product_substrate_ratio()`](https://glycoverse.github.io/glysmith/dev/reference/step_product_substrate_ratio.md)
  computes enzyme-specific abundance ratios for downstream analysis.
  (#59)

### Statistics and enrichment

- New
  [`step_dea_ancova()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ancova.md),
  [`step_linear_model()`](https://glycoverse.github.io/glysmith/dev/reference/step_linear_model.md),
  [`step_fold_change()`](https://glycoverse.github.io/glysmith/dev/reference/step_fold_change.md)
  and
  [`step_set_test()`](https://glycoverse.github.io/glysmith/dev/reference/step_set_test.md)
  support adjusted group tests, model coefficients, pairwise changes and
  joint tests of correlated features. Select a model coefficient or
  contrast with `step_filter_sig_vars(term = "age")`. (#59)
- New
  [`step_dea_sam()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_sam.md)
  and
  [`step_dea_ebam()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ebam.md)
  report permutation results. Use
  [`step_filter_calls()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_calls.md)
  to select a fitted threshold or apply a SAM q-value cutoff. (#59)
- New
  [`step_enrich()`](https://glycoverse.github.io/glysmith/dev/reference/step_enrich.md)
  and six `step_gsea_*()` shortcuts support ranked enrichment. These and
  the existing `step_sig_enrich_*()` steps can analyze proteins
  separately by glycan trait with `scope = "glycan_trait"` and `by`.
  (#59)
- New
  [`step_kmeans()`](https://glycoverse.github.io/glysmith/dev/reference/step_kmeans.md),
  [`step_hclust()`](https://glycoverse.github.io/glysmith/dev/reference/step_hclust.md)
  and
  [`step_som()`](https://glycoverse.github.io/glysmith/dev/reference/step_som.md)
  cluster variables or samples. Use
  [`step_filter_cluster()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_cluster.md)
  to retain selected clusters or map units. (#59)
- New
  [`step_pattern_hunter()`](https://glycoverse.github.io/glysmith/dev/reference/step_pattern_hunter.md)
  finds profiles that follow a group template. Use
  [`step_filter_pattern()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_pattern.md)
  to select by strength, direction and significance. (#59)

### Plots and reports

- Heatmaps, correlation matrices, bubble plots, ROC plots, O-GalNAc
  profiles and top-ten glycan rankings expand the default export page to
  fit labels and legends. Explicit `plot_width` and `plot_height` still
  take precedence. (#61)
- [`polish_report()`](https://glycoverse.github.io/glysmith/dev/reference/polish_report.md)
  checks for Pandoc before rendering and preserves the previous HTML
  report if rendering fails. (#60)
- New
  [`step_bubble()`](https://glycoverse.github.io/glysmith/dev/reference/step_bubble.md)
  plots effect sizes and significance for differential, linear model,
  set test, Cox and correlation results. Use `alpha` and `max_size` to
  control bubble opacity and size. (#59, \#61)
- [`step_heatmap()`](https://glycoverse.github.io/glysmith/dev/reference/step_heatmap.md)
  gains `annotation_col` and `annotation_palette` for a sample strip.
  Both
  [`step_heatmap()`](https://glycoverse.github.io/glysmith/dev/reference/step_heatmap.md)
  and
  [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md)
  accept `raster` and default to `na_col = "#C2C9CF"`. Use `show_names`
  in
  [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md)
  to control axis labels. (#61)
- Use `step_logo(show_legend = FALSE)` to hide the residue key. (#61)
- Dimension reduction and volcano plots accept selected IDs in `label`.
  [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md),
  [`step_plsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_plsda.md)
  and
  [`step_oplsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_oplsda.md)
  can label samples and loading arrows with one vector of IDs. (#61)
- [`step_plot_qc()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_qc.md)
  gains missingness heatmap controls.
  [`step_draw_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_draw_glycans.md)
  gains `layout` and `auto_size` to control cartoon layout and page
  dimensions. (#59)
- Glycan pie charts accept `layout` and `digits`. Use `label` to toggle
  values on glycan bars, including the branch motif bars in
  [`step_plot_n_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_n_glycan_profile.md).
  (#61)
- [`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md)
  gains `show_auc` for curve legends. Use `type = "dotplot"` with
  `show_ci`, `auc_cutoff` and `top_n` to display ranked AUC estimates
  while keeping the complete results table. (#61)
- [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md)
  places observations beside boxes by default and accepts
  `point_position = "overlay"`. Export pages expand to fit the panels
  within `max_width` and `max_height`. (#61)

## glysmith 0.15.1

### Bug fixes

- Package checks for
  [`step_impute()`](https://glycoverse.github.io/glysmith/dev/reference/step_impute.md)
  now work with glyclean versions that export `impute_dreamai()`. The
  supported imputation methods are unchanged. (#54)

## glysmith 0.15.0

### Breaking changes

- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md),
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md),
  and
  [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md)
  no longer accept `glyexp::experiment()` inputs. Use a `GlycomicSE` or
  `GlycoproteomicSE` object. (#52)

## glysmith 0.14.0

### Breaking changes

- The default blueprint preprocesses once, then runs limma and PCA as
  sibling branches. The limma fit feeds a volcano plot and a heatmap of
  significant features. Identification overview and QC now require
  explicit steps; enrichment and trait analysis remain available with
  `enrich = TRUE` and `traits = TRUE`. (#50)
- [`blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint.md)
  connects successive steps with the native R pipe `|>`. Rebuild saved
  blueprints with the new syntax and use direct connections in place of
  the `on` step input selector. Supply independent entry routes as
  separate arguments to
  [`blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint.md).
  (#44)
- Step constructors,
  [`fork()`](https://glycoverse.github.io/glysmith/dev/reference/fork.md),
  and
  [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md)
  take their upstream route as the first argument. Analysis steps reject
  positional, abbreviated and unlisted options. Use exact names from
  step help, such as `step_impute(method = "min_prob")`, and call the
  underlying analysis function directly for backend-only controls. Use
  `upstream |> fork(a, b)` for sibling branches and
  `upstream |> br(name = "scores", route = step_pca())` to add a side
  branch and continue the main route. (#44)
- [`step_filter_row()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_row.md)
  and
  [`step_filter_col()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_col.md)
  replace `step_subset_groups()` and accept glyexp filter predicates on
  variable and sample annotations. Migrate
  `step_subset_groups(groups = c("H", "C"))` to
  `step_filter_col(NULL, group %in% c("H", "C"), .drop_levels = TRUE)`.
  Retained factor levels keep their existing order. (#51)
- Differential steps now emit their fit. Use
  [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md)
  for the selected experiment. Result names identify the producing node
  shown by [`print()`](https://rdrr.io/r/base/print.html). (#40)
- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  drops the unused `normalize_to_try` and `impute_to_try` options.
  Choose a method with
  [`step_normalize()`](https://glycoverse.github.io/glysmith/dev/reference/step_normalize.md)
  or
  [`step_impute()`](https://glycoverse.github.io/glysmith/dev/reference/step_impute.md).
- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  no longer accepts `rep_col`. Remove it from preprocessing calls and
  use `step_plot_qc(rep_col = ...)` for replicate scatter plots. (#45)

### New features

- Analysis steps expose named model, plot and enrichment options in R
  help and AI blueprints, including paired tests with `subject_col`,
  scale-aware fitting with `log_transform`, and heatmap clustering
  controls. (#46)
- New
  [`step_coda()`](https://glycoverse.github.io/glysmith/dev/reference/step_coda.md)
  transforms an experiment or quantified motifs for statistical analysis
  on log-ratio coordinates. It uses
  [`glyclean::auto_coda()`](https://glycoverse.github.io/glyclean/reference/auto_coda.html)
  by default and supports explicit CLR and ALR methods. (#37)
- New
  [`step_draw_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_draw_glycans.md)
  draws SNFG cartoon grids for all unique glycan structures in an
  experiment using
  [`glydraw::draw_cartoons()`](https://glycoverse.github.io/glydraw/reference/draw_cartoons.html),
  paginating automatically when structures exceed `max_n`. (#42)
- New
  [`step_plot_fuc_sia()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_fuc_sia.md),
  [`step_plot_n_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_n_glycan_profile.md)
  and
  [`step_plot_o_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_o_glycan_profile.md)
  summarize fucose and sialic acid combinations, N-glycan structural
  features and O-GalNAc cores. The N-glycan profile draws four plots
  covering glycan type, core features, antenna counts and branch motifs.
  (#49)
- New
  [`step_plot_glycosite_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_glycosite_profile.md)
  plots the distributions of distinct glycans per site and glycosylation
  sites per protein in one blueprint step. (#39)
- New
  [`step_plot_isomers_per_comp()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_isomers_per_comp.md)
  counts distinct annotated structures per composition, and
  [`step_plot_top_n_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_top_n_glycans.md)
  ranks the top ten N-glycans in glycoproteomics with and without
  oligomannose. (#49)
- [`step_plot_qc()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_qc.md)
  gains a `method` argument to select one QC plot and pass its plotting
  options at any preprocessing stage. (#38)
- New
  [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md)
  quantifies custom glycan motif sets from known motif names, glycan
  structure strings, or structure vectors. (#41)
- New
  [`step_remove()`](https://glycoverse.github.io/glysmith/dev/reference/step_remove.md),
  [`step_normalize()`](https://glycoverse.github.io/glysmith/dev/reference/step_normalize.md),
  [`step_impute()`](https://glycoverse.github.io/glysmith/dev/reference/step_impute.md),
  and related preprocessing steps let you select glyclean methods and
  their order in a blueprint. (#38)

### Minor improvements and bug fixes

- [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md)
  supports monosaccharide type and count filters and preserves the
  `"basic"` spelling for generic topological structures.
- [`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md)
  draws curves from the same fit used for the AUC table, including the
  selected positive class.
- [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md)
  applies `n_top` even when the filtered experiment contains 25 or fewer
  variables.

## glysmith 0.13.0

### Breaking changes

- Structure-report tables use `.sample` and `.variable` for axis
  identifiers; update code that reads the former undotted identifier
  columns. Ordinary `sample` and `variable` annotations remain
  available, and conflicting annotation names are repaired without
  dropping values. (#34)

### New features

- [`step_adjust_protein()`](https://glycoverse.github.io/glysmith/dev/reference/step_adjust_protein.md)
  gains `pro_scale` for independently log-transformed protein matrices
  while retaining the raw-input default. (#33)

### Minor improvements and bug fixes

- Analysis reports and top-variable selection support dot-prefixed
  glystats identifiers while preserving ordinary `variable` and `sample`
  annotations and compatibility with older results. (#32)
- Analysis pipelines and metadata conversions preserve SE axis names,
  ordinary annotations, and repeated annotation identifiers. (#34)
- Quiet result export restores an existing message sink after errors and
  nested quiet operations.
- [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md)
  preserves step dependencies and repeatability so dependency checks and
  repeated branch steps work correctly.
- [`cast_plot()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
  returns the plot itself when export dimensions are stored alongside
  it, allowing further ggplot2 customization.
- [`quench_result()`](https://glycoverse.github.io/glysmith/dev/reference/quench_result.md)
  treats an empty overwrite answer as cancellation and preserves
  existing directories unless overwrite is explicitly confirmed.
- [`step_oplsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_oplsda.md)
  counts observed groups in character columns and ignores unused factor
  levels, allowing valid two-group analyses.
- `step_plot_qc(when = NULL)` creates the documented generic QC step
  instead of failing during label selection.

## glysmith 0.12.4

- Package checks now support glyexp 0.19.0 by explicitly specifying the
  experiment type when constructing legacy test fixtures. (#31)

## glysmith 0.12.3

- [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md)
  now requires `glyanno` 0.6.1 or later for compatibility with
  element-wise glycan residue types.

## glysmith 0.12.2

- Documentation now recommends `GlycomicSE` and `GlycoproteomicSE`;
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  and
  [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md)
  accept these containers while retaining legacy input compatibility for
  Stage II of glycoverse/glyexp#15. (#23)

## glysmith 0.12.1

- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  and workflow steps now natively support `GlycomicSE` and
  `GlycoproteomicSE` inputs while retaining `experiment()` compatibility
  across supported `glyexp` versions. (#22)

## glysmith 0.12.0

### Breaking changes

- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  no longer has a `qc_name` argument, no longer passes `qc_name` to
  [`glyclean::auto_clean()`](https://glycoverse.github.io/glyclean/reference/auto_clean.html),
  and no longer removes QC samples after preprocessing. (#20)

### Minor improvements and bug fixes

- Fix the bug that
  [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md)
  sometimes failed to generate boxplots. (#21)
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  no longer asks users about QC sample names. (#20)
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now defaults to ANOVA or t-test for glycomics DEA analysis, instead of
  limma. (8d8ece4)
- Fix the incorrect retry message in
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  when the LLM fails to generate a blueprint. (44a271c)
- AI prompts for
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  are removed from the function documentations. (#19)

## glysmith 0.11.0

### New features

- Add
  [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md)
  for inferring glycan structures from composition using `glyanno`
  (#13).
- Add
  [`step_sig_enrich_ncg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_ncg.md),
  [`step_sig_enrich_wp()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_wp.md),
  and
  [`step_sig_enrich_do()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_do.md)
  functions for Network of Cancer Gene, WikiPathways, and Disease
  Ontology enrichment analysis, respectively (#14).
- AI features now support more model providers including OpenAI,
  Anthropic, Gemini, OpenRouter, and OpenAI-compatible models. The
  default model is still `deepseek-chat` (#15).
- [`polish_report()`](https://glycoverse.github.io/glysmith/dev/reference/polish_report.md)
  with `use_ai = TRUE` now includes a summary of the analysis results at
  the end of the report, generated by the LLM using multimodal reasoning
  (#16).

### Minor improvements and bug fixes

- [`check_glysmith_deps()`](https://glycoverse.github.io/glysmith/dev/reference/check_glysmith_deps.md)
  now checks only the packages required by the supplied blueprint,
  instead of asking users to install every optional dependency.
  Step-specific glycoverse packages are optional again, with
  installation guidance for the glycoverse r-universe repository (#17).
- Enrichment analysis now uses `glyfun` instead of `glystats`, as
  enrichment analysis functions in `glystats` have been deprecated in
  favor of `glyfun` (#10).
- [`quench_result()`](https://glycoverse.github.io/glysmith/dev/reference/quench_result.md)
  no longer leaves a stray `Rplots.pdf` in the working directory (#18).

## glysmith 0.10.1

### Minor improvements and bug fixes

- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  removes QC samples after preprocessing as documented.

## glysmith 0.10.0

### Breaking Changes

- Split
  [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md)
  into two separate functions:
  - [`step_quantify_dynamic_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_dynamic_motifs.md):
    For quantifying all possible motifs using
    [`glymotif::dynamic_motifs()`](https://glycoverse.github.io/glymotif/reference/dynamic_motifs.html).
    Works with any glycan type.
  - [`step_quantify_branch_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_branch_motifs.md):
    For quantifying N-glycan branch motifs using
    [`glymotif::branch_motifs()`](https://glycoverse.github.io/glymotif/reference/branch_motifs.html).
    Only works with N-glycans.
- Removed
  [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md)
  function entirely.
- Updated all downstream steps to accept the new data types
  (`dynamic_motif_exp`, `sig_dynamic_motif_exp`, `branch_motif_exp`,
  `sig_branch_motif_exp`) instead of the old
  `motif_exp`/`sig_motif_exp`.
- Differentiated DEA results: `dynamic_motif_exp` now generates
  `dynamic_dma_res` and `branch_motif_exp` generates `branch_dma_res`.

### Minor improvements and bug fixes

- Add a vignette about creating a blueprint manually.

## glysmith 0.9.1

### Minor improvements and bug fixes

- Update dependency strategy to use the r-universe repo.

## glysmith 0.9.0

### New features

- Add `loadings` and `screeplot` parameters to
  [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md)
  for optional generation of loading plots and scree plots.
- Add
  [`check_glysmith_deps()`](https://glycoverse.github.io/glysmith/dev/reference/check_glysmith_deps.md)
  for checking and installing optional dependencies required by
  blueprint steps.
- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  now checks if all dependencies are installed before the actual
  analysis.

### Minor improvements and bug fixes

- Add `ReactomePA` to Suggests for pathway enrichment analysis.

## glysmith 0.8.1

### Minor improvements and bug fixes

- Fix a bug in
  [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md)
  that bisecting GlcNAc was regarded as a branching GlcNAc.
- Fix a failing test introduced be dplyr 1.2.0.

## glysmith 0.8.0

### Minor improvements and bug fixes

- Implemented single-question flow in
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  and
  [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md)
  for a more streamlined user experience.
- Q&A context is now preserved when modifying blueprints with
  [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md).
- Improved error messages for steps in branches with missing
  dependencies.
- Fun fact now displays only once at the start of AI interactions.
- Enhanced LLM prompting with atomic question guidance for better
  clarification questions.
- Changed default model from deepseek-reasoner to deepseek-chat.

## glysmith 0.7.0

### Breaking changes

- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  now does not generate QC plots anymore. The QC plots are now generated
  by
  [`step_plot_qc()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_qc.md).

### New features

- Add
  [`step_plot_qc()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_qc.md)
  for generating Quality Control plots.
- Add
  [`step_cox()`](https://glycoverse.github.io/glysmith/dev/reference/step_cox.md)
  for Cox proportional hazards survival analysis.
- Add
  [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md)
  for correlation analysis.
- Add
  [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md)
  for generating boxplots of significant variables.
- Add
  [`step_plsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_plsda.md)
  and
  [`step_oplsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_oplsda.md)
  for supervised dimensionality reduction.
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now includes sample_info and var_info summaries in LLM context for
  better suggestions.
- [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md)
  now has clarification question capability.

### Minor improvements and bug fixes

- Improved LLM prompt for vague inputs and minimal blueprints in
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md).
- Added Hmisc to Suggests for
  [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md)
  dependency.
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  UI has been optimized.
- Optimize the speed of
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  and
  [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md).
- AI prompts of some steps have been updated.
- Per-plot width and height are now customizable in step functions.

## glysmith 0.6.0

### New features

- Add
  [`step_adjust_protein()`](https://glycoverse.github.io/glysmith/dev/reference/step_adjust_protein.md)
  for adjusting glycoform quantification by protein expression.
- Add
  [`step_logo()`](https://glycoverse.github.io/glysmith/dev/reference/step_logo.md)
  for generating logo plots.
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now asks clarifying questions to better understand user requirements.
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now asks the user to confirm the blueprint before returning it.

### Minor improvements and bug fixes

- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  has a better UI/UX.
- Updated the system prompt of
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  to improve its understanding of step usage.
- Fixed a bug where
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  could not access step parameters.
- Fixed a bug on Windows where file paths generated by the LLM could not
  be parsed.

## glysmith 0.5.1

### Minor improvements and bug fixes

- Depends on `glyclean` 0.10.0.

## glysmith 0.5.0

### New features

- LLM-powered report generation is updated largely.
  - The report structure (sections to include, orders of figures and
    text chunks, etc.) is now determined by the LLM.
  - Titles, subtitles, figure titles are now polished by the LLM.
  - A text description of each figure is now generated by the LLM using
    multimodal reasoning.
- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  now also generates Quality Control (QC) plots.
- Add
  [`cast_data()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
  to fetch data from `glysmith_result` object.
- When the `name` parameter is not specified in
  [`cast_plot()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md),
  [`cast_table()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md),
  or
  [`cast_data()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md),
  the functions return the names of all available objects. This makes it
  easier to know what objects are available.
- Add
  [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md)
  to modify a blueprint using natural language.

### Minor improvements and bug fixes

- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now prints a brief description of the blueprint to console, instead of
  an explanation of why the steps are chosen. There is a slight
  difference in the wording.
- Optimize the prompt of
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  to let it group steps using
  [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md).
  Also, it now understands all step arguments and can use them if
  needed.
- “Tables” section is removed from the report. It is duplicated with the
  README.md file generated by
  [`quench_result()`](https://glycoverse.github.io/glysmith/dev/reference/quench_result.md).
- Add a new vignette about AI features.

## glysmith 0.4.0

### Breaking changes

- The dynamic argument mechanism was removed. Now you can directly pass
  arguments to the step functions.

### New features

- Added
  [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md)
  for creating branches in a blueprint.
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  also supports blueprints with branches now.
- [`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md)
  now support covariates and paired comparison, via the `covariate_cols`
  and `subject_col` arguments.

### Minor improvements and bug fixes

- Fix the issue that blank lines were printed to console when the
  package is first loaded in one session.
- Update system prompt and the reflection strategy in
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  to make the LLM work better.
- Fix a dependency issue of
  [`step_dea_kruskal()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_kruskal.md).
- Update the Get Started vignette to introduce
  [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md).

## glysmith 0.3.1

### Minor improvements and bug fixes

- Fix deployment issue on r-universe.

## glysmith 0.3.0

### New features

- Added
  [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md)
  for quantifying glycan motifs. Updated relevant steps to support the
  `on` parameter for `motif_exp` experiments.
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now prints an LLM-generated explanation to the console before
  returning the blueprint.
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  now supports an `exp` argument, accepting a `glyexp::experiment()`
  object, to provide more accurate, context-aware suggestions.

### Minor improvements and bug fixes

- Refined step documentation to improve clarity and optimize
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  performance.
- Enhanced error messages for failed steps.
- Suppressed a harmless warning in
  [`quench_result()`](https://glycoverse.github.io/glysmith/dev/reference/quench_result.md)
  when used with
  [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md).
- Console messages from
  [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md)
  now include the experiment name during
  [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md).
- Moved several dependencies (`pROC`, `Rtsne`, `uwot`,
  `EnhancedVolcano`, `org.Hs.eg.db`, `clusterProfiler`, `ggplotify`,
  `pheatmap`, and `factoextra`) to “Suggests”. These are now
  automatically checked and installed when required by blueprint steps.

## glysmith 0.2.0

### New features

- Add
  [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  use a Large Language Model to generate a blueprint from user prompt.
- Add
  [`step_tsne()`](https://glycoverse.github.io/glysmith/dev/reference/step_tsne.md)
  for t-distributed Stochastic Neighbor Embedding.
- Add
  [`step_umap()`](https://glycoverse.github.io/glysmith/dev/reference/step_umap.md)
  for Uniform Manifold Approximation and Projection.
- Add
  [`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md)
  for Receiver Operating Characteristic analysis.
- [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md)
  now also generates loading plot and screeplot, besides the individual
  plot.
- [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md)
  (along with the newly added
  [`step_tsne()`](https://glycoverse.github.io/glysmith/dev/reference/step_tsne.md)
  and
  [`step_umap()`](https://glycoverse.github.io/glysmith/dev/reference/step_umap.md))
  now has an `on` parameter to control which experiment to perform the
  analysis on.

### Minor improvements and bug fixes

- Update report content of
  [`step_ident_overview()`](https://glycoverse.github.io/glysmith/dev/reference/step_ident_overview.md).
  This is to adapt to the new
  [`glyexp::summarize_experiment()`](https://glycoverse.github.io/glyexp/reference/summarize_experiment.html)
  function introduced in `glyexp` 0.11.0.
- Update
  [`blueprint_default()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint_default.md):
  [`step_ident_overview()`](https://glycoverse.github.io/glysmith/dev/reference/step_ident_overview.md)
  is now the first step, before
  [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md).
- Fix the bug that report content of DEA step for derived traits has “NA
  vs NA” contrast.
- Some plot names, table names, or step IDs have been changed to be more
  consistent.
- Update documentations of some step functions to better reflect their
  usage.
- `glysmith_result` now has a `data` field to store the data generated
  by the blueprint.

## glysmith 0.1.0

- First GitHub release.
