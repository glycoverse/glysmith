# Package index

## All functions

- [`blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint.md)
  : Compose a tree of analytical steps
- [`blueprint_default()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint_default.md)
  : Default group-comparison blueprint
- [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md) :
  Run a single side route
- [`cast_exp()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
  [`cast_plot()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
  [`cast_table()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
  [`cast_data()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
  : Get Data from GlySmith Result
- [`check_glysmith_deps()`](https://glycoverse.github.io/glysmith/dev/reference/check_glysmith_deps.md)
  : Check glysmith dependencies for a blueprint
- [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  : Perform the Whole Analysis Pipeline
- [`forge_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md)
  [`clear_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md)
  : Reuse unchanged steps across blueprint runs
- [`forge_pool()`](https://glycoverse.github.io/glysmith/dev/reference/forge_pool.md)
  [`close_pool()`](https://glycoverse.github.io/glysmith/dev/reference/forge_pool.md)
  : Reuse local R workers across analyses
- [`fork()`](https://glycoverse.github.io/glysmith/dev/reference/fork.md)
  : Fan out from the current blueprint output
- [`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md)
  **\[experimental\]** : Create a Blueprint using Natural Language
- [`modify_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/modify_blueprint.md)
  **\[experimental\]** : Modify a Blueprint using Natural Language
- [`polish_report()`](https://glycoverse.github.io/glysmith/dev/reference/polish_report.md)
  : Render a HTML Report for GlySmith Results
- [`quench_result()`](https://glycoverse.github.io/glysmith/dev/reference/quench_result.md)
  : Save GlySmith Result
- [`step_add_meta_properties()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_meta_properties.md)
  : Add structural properties to variable annotations
- [`step_add_site_seq()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_site_seq.md)
  : Annotate the sequence surrounding each glycosylation site
- [`step_adjust_protein()`](https://glycoverse.github.io/glysmith/dev/reference/step_adjust_protein.md)
  : Step: Adjust Protein Abundance
- [`step_aggregate()`](https://glycoverse.github.io/glysmith/dev/reference/step_aggregate.md)
  : Aggregate abundances by glycan or glycopeptide identifier
- [`step_annotate_glytoucan()`](https://glycoverse.github.io/glysmith/dev/reference/step_annotate_glytoucan.md)
  : Add GlyTouCan accessions from a local structure lookup
- [`step_biosynthesis_network()`](https://glycoverse.github.io/glysmith/dev/reference/step_biosynthesis_network.md)
  : Reconstruct one biosynthesis network across all input glycans
- [`step_bubble()`](https://glycoverse.github.io/glysmith/dev/reference/step_bubble.md)
  : Plot effect size and significance from a fitted analysis
- [`step_coda()`](https://glycoverse.github.io/glysmith/dev/reference/step_coda.md)
  : Compositional data transformation
- [`step_correct_batch_effect()`](https://glycoverse.github.io/glysmith/dev/reference/step_correct_batch_effect.md)
  : Correct batch effects
- [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md)
  : Step: Correlation Analysis
- [`step_cox()`](https://glycoverse.github.io/glysmith/dev/reference/step_cox.md)
  : Step: Cox Proportional Hazards Model
- [`step_dea_ancova()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ancova.md)
  : Differential analysis using ANCOVA
- [`step_dea_anova()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_anova.md)
  : Differential analysis using ANOVA
- [`step_dea_ebam()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ebam.md)
  : Compare two independent groups with EBAM
- [`step_dea_kruskal()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_kruskal.md)
  : Differential analysis using the Kruskal-Wallis test
- [`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md)
  : Differential analysis using limma
- [`step_dea_sam()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_sam.md)
  : Compare two independent groups with SAM
- [`step_dea_ttest()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ttest.md)
  : Differential analysis using a t-test
- [`step_dea_wilcox()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_wilcox.md)
  : Differential analysis using the Wilcoxon test
- [`step_derive_traits()`](https://glycoverse.github.io/glysmith/dev/reference/step_derive_traits.md)
  : Step: Derived Trait Calculation
- [`step_detect_batch_effect()`](https://glycoverse.github.io/glysmith/dev/reference/step_detect_batch_effect.md)
  : Test for batch effects in each feature
- [`step_draw_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_draw_glycans.md)
  : Step: Draw Glycan Structures
- [`step_enhance_composition()`](https://glycoverse.github.io/glysmith/dev/reference/step_enhance_composition.md)
  : Refine generic glycan compositions
- [`step_enhance_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_enhance_structure.md)
  : Refine glycan structures with database candidates
- [`step_enrich()`](https://glycoverse.github.io/glysmith/dev/reference/step_enrich.md)
  : Enrich proteins or glycan traits by ORA or GSEA
- [`step_filter_calls()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_calls.md)
  : Retain features called by SAM or EBAM
- [`step_filter_cluster()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_cluster.md)
  : Retain selected clusters or map units
- [`step_filter_col()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_col.md)
  : Filter experiment samples by column annotations
- [`step_filter_pattern()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_pattern.md)
  : Select features by template correlation
- [`step_filter_row()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_row.md)
  : Filter experiment variables by row annotations
- [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md)
  : Filter the experiment used for a differential fit
- [`step_filter_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_structure.md)
  : Filter rows by a structural glycan pattern
- [`step_fold_change()`](https://glycoverse.github.io/glysmith/dev/reference/step_fold_change.md)
  : Calculate pairwise abundance fold changes
- [`step_gsea_do()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_do.md)
  : Gene set enrichment analysis with DO
- [`step_gsea_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_go.md)
  : Gene set enrichment analysis with GO
- [`step_gsea_kegg()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_kegg.md)
  : Gene set enrichment analysis with KEGG
- [`step_gsea_ncg()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_ncg.md)
  : Gene set enrichment analysis with NCG
- [`step_gsea_reactome()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_reactome.md)
  : Gene set enrichment analysis with Reactome
- [`step_gsea_wp()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_wp.md)
  : Gene set enrichment analysis with WikiPathways
- [`step_hclust()`](https://glycoverse.github.io/glysmith/dev/reference/step_hclust.md)
  : Cluster abundance profiles hierarchically
- [`step_heatmap()`](https://glycoverse.github.io/glysmith/dev/reference/step_heatmap.md)
  : Step: Heatmap
- [`step_ident_overview()`](https://glycoverse.github.io/glysmith/dev/reference/step_ident_overview.md)
  : Step: Identification Overview
- [`step_impute()`](https://glycoverse.github.io/glysmith/dev/reference/step_impute.md)
  : Impute missing abundances
- [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md)
  : Step: Infer Glycan Structures
- [`step_kmeans()`](https://glycoverse.github.io/glysmith/dev/reference/step_kmeans.md)
  : Cluster abundance profiles with k-means
- [`step_linear_model()`](https://glycoverse.github.io/glysmith/dev/reference/step_linear_model.md)
  : Fit a formula-based linear model
- [`step_logo()`](https://glycoverse.github.io/glysmith/dev/reference/step_logo.md)
  : Step: Logo Plot
- [`step_normalize()`](https://glycoverse.github.io/glysmith/dev/reference/step_normalize.md)
  : Normalize sample abundances
- [`step_oplsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_oplsda.md)
  : Step: Orthogonal Partial Least Squares Discriminant Analysis
  (OPLS-DA)
- [`step_pattern_hunter()`](https://glycoverse.github.io/glysmith/dev/reference/step_pattern_hunter.md)
  : Find abundance profiles that follow a group template
- [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md)
  : Step: Principal Component Analysis (PCA)
- [`step_plot_fuc_sia()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_fuc_sia.md)
  : Step: Fucosylation and sialylation
- [`step_plot_glycosite_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_glycosite_profile.md)
  : Step: Plot the glycosite profile
- [`step_plot_isomers_per_comp()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_isomers_per_comp.md)
  : Step: Annotated structures per composition
- [`step_plot_n_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_n_glycan_profile.md)
  : Step: N-glycan profile
- [`step_plot_o_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_o_glycan_profile.md)
  : Step: O-GalNAc core profile
- [`step_plot_qc()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_qc.md)
  : Step: Plot QC
- [`step_plot_top_n_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_top_n_glycans.md)
  : Step: Top ten N-glycans
- [`step_plsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_plsda.md)
  : Step: Partial Least Squares Discriminant Analysis (PLS-DA)
- [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
  : Step: Preprocessing
- [`step_product_substrate_ratio()`](https://glycoverse.github.io/glysmith/dev/reference/step_product_substrate_ratio.md)
  : Calculate enzyme product-to-substrate abundance ratios
- [`step_pseudo_glycome()`](https://glycoverse.github.io/glysmith/dev/reference/step_pseudo_glycome.md)
  : Aggregate glycoproteomic measurements into a pseudo-glycome
- [`step_quantify_branch_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_branch_motifs.md)
  : Step: Quantify Branch Motifs
- [`step_quantify_dynamic_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_dynamic_motifs.md)
  : Step: Quantify Dynamic Motifs
- [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md)
  : Step: Quantify Motifs
- [`step_remove()`](https://glycoverse.github.io/glysmith/dev/reference/step_remove.md)
  : Filter features by abundance or missingness
- [`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md)
  : Step: ROC Analysis
- [`step_set_test()`](https://glycoverse.github.io/glysmith/dev/reference/step_set_test.md)
  : Test correlated sets of variables
- [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md)
  : Step: Significant Variables Boxplot
- [`step_sig_enrich_do()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_do.md)
  : Over-representation analysis with DO
- [`step_sig_enrich_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_go.md)
  : Over-representation analysis with GO
- [`step_sig_enrich_kegg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_kegg.md)
  : Over-representation analysis with KEGG
- [`step_sig_enrich_ncg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_ncg.md)
  : Over-representation analysis with NCG
- [`step_sig_enrich_reactome()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_reactome.md)
  : Over-representation analysis with Reactome
- [`step_sig_enrich_wp()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_wp.md)
  : Over-representation analysis with WikiPathways
- [`step_som()`](https://glycoverse.github.io/glysmith/dev/reference/step_som.md)
  : Map profiles to a self-organizing grid
- [`step_transform_log()`](https://glycoverse.github.io/glysmith/dev/reference/step_transform_log.md)
  : Log-transform abundances
- [`step_tsne()`](https://glycoverse.github.io/glysmith/dev/reference/step_tsne.md)
  : Step: t-SNE
- [`step_umap()`](https://glycoverse.github.io/glysmith/dev/reference/step_umap.md)
  : Step: UMAP
- [`step_volcano()`](https://glycoverse.github.io/glysmith/dev/reference/step_volcano.md)
  : Step: Volcano Plot
- [`step_zero_to_na()`](https://glycoverse.github.io/glysmith/dev/reference/step_zero_to_na.md)
  : Convert zero abundances to missing values
- [`write_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/write_blueprint.md)
  [`read_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/write_blueprint.md)
  : Save or Load a Blueprint
