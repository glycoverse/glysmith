# Analysis step parameters

This audit covers the 45 exported analysis constructors on GlySmith main at `593b2d8`, including the removal of `step_preprocess(rep_col)` in #45. The release comparison for NEWS is v0.13.0. The proposed read steps in #43 belong to a separate change.

## Calling a step

In `step_x(.upstream = NULL, ..., option = value)`, only the upstream route can be positional. Options use their full names. This applies to native pipes, direct calls, programmatic construction and AI-generated routes. The dots catch unused arguments. `blueprint()` and `fork()` collect routes through their own dots.

The incoming route supplies experiment and fit objects. A plot step's `plot_width` and `plot_height` set export dimensions in inches via `ctx_add_plot()`. Where the underlying glyvis function also exposes `width` and `height`, these set the plot area in millimetres. Throughout the tables, **plot appearance** denotes the glyvis parameters `title`, `width`, `height`, `fontsize`, `family` and `palette`. The step help gives the defaults and accepted values.

## Preprocessing and QC

| Step | Consumer and input |
| --- | --- |
| `step_ident_overview` | `count_struct` → `glyexp::summarize_experiment()`. |
| `step_preprocess` | `group_col`, `batch_col`, `remove_preset`, `batch_prop_threshold`, `check_batch_confounding`, `batch_confounding_threshold`, `standardize_variable`, `seed` → `glyclean::auto_clean()`. Grouping affects removal and batch handling. The confounding threshold applies when testing is enabled. |
| `step_plot_qc` | `when` sets stage, plot names and the panel recipe. `method` selects one `glyclean::plot_*` function. The panel uses `batch_col` and `rep_col` to add eligible plots. Single-plot settings are listed below. |
| `step_zero_to_na` | Incoming experiment → `glyclean::zero_to_na()`. |
| `step_remove` | `method` selects `auto_remove()` or `remove_*` in glyclean. Automatic removal takes `preset` and `group_col`. Manual filters take `by` and `strict`. Rare filtering also takes `prop`, `n` and `min_n`. Low variance, low CV and low expression take `var_cutoff`, `cv_cutoff` and `percentile`, respectively. |
| `step_normalize` | `method` selects `auto_normalize()` or `normalize_*` in glyclean. The method table below lists all tuning options. |
| `step_impute` | `method` selects `auto_impute()` or `impute_*` in glyclean. The method table distinguishes the step selector from DreamAI's component selector. |
| `step_aggregate` | `to_level`, `standardize_variable`, `f`, `seed` → `glyclean::aggregate()`. A null target level lets glyclean infer the appropriate level. |
| `step_detect_batch_effect` | `batch`, `group` → `glyclean::detect_batch_effect()`. The step stores per-feature p-values. |
| `step_correct_batch_effect` | Automatic → `glyclean::auto_correct_batch_effect(group_col, batch_col, prop_threshold, check_confounding, confounding_threshold)`. ComBat and limma → `glyclean::correct_batch_effect(method, batch, group, check_confounding, confounding_threshold)`. For auto, omitting `batch_col` uses the backend's `"batch"` default. Explicit `NULL` disables batch correction. |
| `step_transform_log` | `base` → `glyclean::transform_log()`. |
| `step_subset_groups` | `groups` → GlySmith's sample selection and factor releveling. `NULL` skips the step. |
| `step_adjust_protein` | `pro_expr_path` → GlySmith file reader → `pro_expr_mat` in `glyclean::adjust_protein()`. `method` and `pro_scale` go to that function. A missing path skips the step. |
| `step_coda` | `method` selects `glyclean::auto_coda()`, `transform_clr()` or `transform_alr()`. Each takes `by`, `gamma`, `group_scales`, `seed`. Group-specific scales require grouping. |

| Step | Selected method | Options sent to the selected function |
| --- | --- | --- |
| Normalize | auto, median, median_abs, total_area | None |
| Normalize | median_quotient, quantile, loessf, loesscyc, rlr, rlrma | `by` |
| Normalize | rlrmacyc | `by`, `n_iter` |
| Normalize | vsn | `by`, `seed` |
| Impute | auto | `seed` |
| Impute | zero, sample_min, half_sample_min | None |
| Impute | sw_knn, fw_knn | `by`, `seed`, `k` |
| Impute | bpca, ppca, svd, miss_forest | `by`, `seed` |
| Impute | min_prob | `by`, `q`, `tune.sigma`, `seed` |
| Impute | dreamai | `by`, `seed`. `dreamai_methods` selects DreamAI's `method`. `NULL` retains its ensemble default. The explicitly supported backend options are `k` for KNN/ADMIN and `iter_SpectroFM` for SpectroFM. Omission uses DreamAI's defaults, including its own neighbor count. This method requires a glyclean build exporting `impute_dreamai()` and its external runtime. |
| QC | missing_heatmap, tic_bar, rank_abundance | None |
| QC | missing_bar | `on` |
| QC | int_boxplot, rle, cv_dent | `by` |
| QC | batch_pca | `batch_col` |
| QC | rep_scatter | Required `rep_col`, optional `n_pairs` and `seed` |

The automatic normalization and imputation functions in glyclean 0.17.1 validate a `group_col` argument, then call their strategy helpers without it. Neither algorithm groups samples. The two step interfaces exclude this ineffective option. Use a manual method accepting `by` for within-group analysis. `step_preprocess()` also removes `normalize_to_try` and `impute_to_try`, which the supported `auto_clean()` never consumes. Replicate QC belongs to `step_plot_qc()`.

The former unrestricted dots hid method mistakes until execution. In particular, single QC plots could silently discard `batch_col` or `rep_col`. Each multimethod constructor now checks options supplied for that method, including explicit nulls, and forwards only those supplied. The default QC panel still generates its predefined plots and skips unavailable batch or replicate columns.

## Fits, filters and enrichment

Every differential step passes `group_col`, `p_adj_method`, `add_info`, `log_transform` and `subject_col` to its matching glystats fit. The shared `filter_p_adj_cutoff`, `filter_p_val_cutoff` and `filter_fc_cutoff` are defaults carried **with the fit** to a connected significance filter. They do not alter the fit. Each filter branch can override them independently.

| Step | Additional routing |
| --- | --- |
| `step_dea_limma` | `covariate_cols`, `ref_group`, `contrasts` → `glystats::gly_limma()`. |
| `step_dea_ttest`, `step_dea_wilcox` | `ref_group` → `glystats::gly_ttest()` or `gly_wilcox()`. Pair by setting `subject_col`. |
| `step_dea_anova`, `step_dea_kruskal` | `contrasts`, `subset` → `glystats::gly_anova()` or `gly_kruskal()`. `subset` selects samples for fitting. `filter_on`, `filter_comparison` go to the filter. |
| `step_filter_sig_vars` | `p_adj_cutoff`, `p_val_cutoff`, `fc_cutoff`, `on`, `comparison` → the fit-specific `glystats::filter_sig_vars()` method. `on` selects an omnibus main or post-hoc test. `comparison` selects a limma contrast or an omnibus post-hoc comparison. A missing option inherits its upstream value. An explicit `NULL` clears it where the method permits. The linear-model-only `term` has no producing step. |
| `step_cox` | `time_col`, `event_col` → eligibility check and `glystats::gly_cox()`. The fit also takes `p_adj_method`, `add_info`, `log_transform`. The report uses unadjusted p-values if adjustment is disabled. |
| `step_correlation` | `on` (compatibility spelling `on_cor`), `method`, `p_adj_method`, `log_transform` → `glystats::gly_cor()`. `label`, `digits`, `triangle` and plot appearance → `glyvis::plot_corrplot()`. Digits control displayed labels. |
| `step_roc` | `group_col`, `pos_class`, `add_info`, `log_transform` → `glystats::gly_roc()`. Eligibility uses the same group column. `glyvis::plot_roc()` receives fitted coordinates for up to ten highest-AUC variables and plot appearance. Curve type and top-ten selection are fixed. Dotplot-only cutoffs are excluded. |

The six enrichment steps below pass `dea_p_cutoff` and `dea_log2fc_cutoff` to glyfun's protein selection. `p_adj_method`, `p_cutoff`, `q_cutoff`, `min_gs_size` and `max_gs_size` configure enrichment. The fit must supply protein annotations, adjusted p-values and abundance fold changes. `universe = "detected"` obtains background proteins from the experiment via `glyfun::detected_universe()`. The default `"all"` retains the database background. `plot_type` selects GlySmith's enrichment plot renderer.

| Step | Consumer | Database-specific options |
| --- | --- | --- |
| `step_sig_enrich_go` | `glyfun::enrich_ora_go()` | `orgdb`, `ont` |
| `step_sig_enrich_kegg` | `glyfun::enrich_ora_kegg()` | `organism`, default `"hsa"` |
| `step_sig_enrich_reactome` | `glyfun::enrich_ora_reactome()` | `organism`, default `"human"` |
| `step_sig_enrich_ncg` | `glyfun::enrich_ora_ncg()` | Human NCG database |
| `step_sig_enrich_wp` | `glyfun::enrich_ora_wp()` | `organism`, default `"Homo sapiens"` |
| `step_sig_enrich_do` | `glyfun::enrich_ora_do()` | `ont`, `organism`, default organism `"hsa"` |

## Dimension reduction and visualizations

All five dimension-reduction fits take `add_info` and `log_transform`. The sample plots take `groups`, `label`, `add_ellipse`, `point_size`, `alpha` and plot appearance. In PCA, t-SNE and UMAP, `group_col` selects a result annotation for coloring. In PLS-DA and OPLS-DA, `group_col` selects the model response and supplies the default score groups. A supplied `groups` vector controls the display independently. The step chooses the types of plots it produces.

| Step | Fit and plot consumers |
| --- | --- |
| `step_pca` | `center`, `scale` → `glystats::gly_pca()`. `loadings`, `screeplot` control additional outputs. `axes` → scores/loadings, `top_n` → loadings in `glyvis::plot_pca()`. |
| `step_tsne` | `dims`, `perplexity` → `glystats::gly_tsne()`. Display options → `glyvis::plot_tsne()`. |
| `step_umap` | `n_neighbors`, `n_components` → `glystats::gly_umap()`. Display options → `glyvis::plot_umap()`. |
| `step_plsda` | `ncomp`, `scale` → `glystats::gly_plsda()`. `top_n` limits loadings/VIP in `glyvis::plot_plsda()`. The second predictive component enables two-dimensional plots. |
| `step_oplsda` | `pred_i`, `ortho_i`, `scale` → `glystats::gly_oplsda()`. `y_type` selects the second score/loading axis, `top_n` controls loadings/VIP in `glyvis::plot_oplsda()`. Two-dimensional plots require the selected component. |
| `step_heatmap` | `scale`, `log_transform`, `cluster_rows`, `cluster_cols`, `row_cluster_tree`, `col_cluster_tree`, `show_rownames`, `show_colnames`, `na_col` and plot appearance → `glyvis::plot_heatmap()`. |
| `step_logo` | `n_aa`, `fasta`, `tax_id`, `logo_args` and plot appearance → `glyvis::plot_logo()`. Taxonomy applies to UniProt lookups. The named list `logo_args` is an explicit glyvis glyph option. |
| `step_sig_boxplot` | `n_top` caps features selected from the incoming filtered experiment by adjusted p-value, or raw p-value when adjustment is disabled. `panel_width`, `panel_height`, `min_width`, `min_height`, `max_width`, `max_height` control export sizing. `ncol` sets facet columns and informs sizing. `label_width`, `scales`, `log_transform`, `points` and plot appearance → `glyvis::plot_boxplot()`. The fit supplies the grouping and the step selects variables. |
| `step_volcano` | `log2fc_cutoff`, `p_cutoff`, `p_col`, `label`, `point_size`, `alpha` and plot appearance → the fit method of `glyvis::plot_volcano()`. GlySmith iterates limma contrasts. The fit supplies the test and the statistics. |
| `step_plot_glycosite_profile` | `weight` and plot appearance → both `glyvis::plot_glycans_per_site()` and `plot_sites_per_protein()`. Only the first consumes `glycan_col`. Abundance weighting requires glydet and linear abundances. |
| `step_draw_glycans` | GlySmith selects and paginates distinct structure annotations. `max_n`, `nrow`, `ncol` control pages and grids. `show_linkage`, `orient`, `highlight`, `style`, `red_end` → `glydraw::draw_cartoons()`. |

## Structure, traits and motifs

| Step | Consumer and exceptions |
| --- | --- |
| `step_infer_structure` | `species`, `structure_level`, `mono_type`, `mono_range` → `glyanno::comp_to_struc()` database filters. The experiment supplies compositions and glycan type. The step requires one best match per feature. The legacy `"basic"` level selects generic topological structures. |
| `step_derive_traits` | `trait_fns`, `mp_fns`, `mp_cols` → `glydet::derive_traits()`. |
| `step_quantify_motifs` | `motifs`, `method`, `alignments`, `ignore_linkages` → `glydet::quantify_motifs()`. A missing motif set skips the step. A motif specification supplies its own matching rules. |
| `step_quantify_dynamic_motifs` | `max_size` → `glymotif::dynamic_motifs()`. The resulting specification and `method` → `glydet::quantify_motifs()`. |
| `step_quantify_branch_motifs` | `glymotif::branch_motifs()` supplies the specification for N-glycans. `method` → `glydet::quantify_motifs()`. |

## Integration and compatibility

- Options formerly reachable only through dots are now explicit where the owning Glycoverse API names them. This includes model transforms, pairing, fitted annotations, plot controls, database options and enrichment cutoffs. Previously inaccessible ROC fitting and plotting options now use a single fit. The boxplot cap now also applies when fewer than 26 variables reach the step.
- Statistical models accept documented Glycoverse options. For additional engine arguments such as `prcomp(rank.)`, `aov(weights)` or `missForest(ntree)`, call the underlying analysis function directly. Fitted-result plots omit experiment-only `stats_args`. The wrapper cannot run a second analysis with independent model settings.
- AI descriptions read the step's own Rd and match individual names, including parameters documented together. Generated expressions use literal values, vectors and lists. Custom R functions, fitted trees and style objects are available to native R callers.
- The Studio checkout inspected for this audit pins its engine in `backend/glysmith.commit` and checks the previous route operator in `backend/service.R`. Its `backend/runner.R` uses that operator. On adopting this API, the runner needs native constructor connections and structural forks. The registry in `backend/registry.R` and controls in `src/parameters.jsx` need exact parameter names, a method-specific choice of fields and separate states for omitted values and explicit JSON null. In particular, filling every optional field with its displayed default changes the meaning of branch filters and can supply options forbidden by the selected method.
- Package minimums for the new public calls are glystats 0.15.1 for explicit omnibus contrasts and sample subsets, glyanno 0.7.0 for database filter arguments, and glydb 0.7.0 for independent structure and monosaccharide resolution. DreamAI is optional. Read steps from #43 need their own constructor and AI-schema check when integrated.
