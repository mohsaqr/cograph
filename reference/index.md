# Package index

## Base R plotting

- [`splot.net_bootstrap()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.tna_communities()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.cograph_communities()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.net_mlvar()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.netobject()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.boot_glasso()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.wtna_mixed()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.net_permutation()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot()`](https://sonsoles.me/cograph/reference/splot.md) : Base R
  Graphics Network Plotting
- [`sn_save()`](https://sonsoles.me/cograph/reference/sn_save.md) : Save
  Network Visualization

## Plotting based on `ggplot2`

- [`soplot()`](https://sonsoles.me/cograph/reference/soplot.md)
  [`sn_render()`](https://sonsoles.me/cograph/reference/soplot.md) :
  Plot Cograph Network
- [`sn_ggplot()`](https://sonsoles.me/cograph/reference/sn_ggplot.md) :
  Convert Network to ggplot2
- [`sn_save_ggplot()`](https://sonsoles.me/cograph/reference/sn_save_ggplot.md)
  : Save as ggplot2

## Transition Network Analysis

- [`from_tna()`](https://sonsoles.me/cograph/reference/from_tna.md) :
  Convert a tna object to cograph parameters
- [`plot_tna()`](https://sonsoles.me/cograph/reference/plot_tna.md)
  [`tplot()`](https://sonsoles.me/cograph/reference/plot_tna.md) :
  TNA-Style Network Plot (qgraph Compatible)
- [`plot_htna()`](https://sonsoles.me/cograph/reference/plot_htna.md)
  [`htna()`](https://sonsoles.me/cograph/reference/plot_htna.md) : Plot
  Heterogeneous TNA Network (Multi-Group Layout)

## Multi-Cluster TNA Network Plot

- [`plot_mtna()`](https://sonsoles.me/cograph/reference/plot_mtna.md)
  [`mtna()`](https://sonsoles.me/cograph/reference/plot_mtna.md) :
  Multi-Cluster TNA Network Plot

## Multilevel Network Visualization

- [`plot_mlna()`](https://sonsoles.me/cograph/reference/plot_mlna.md)
  [`mlna()`](https://sonsoles.me/cograph/reference/plot_mlna.md) :
  Multilevel Network Visualization

## Wrangling

Reshaping a network: selecting, thresholding, restructuring and editing.
Every verb takes any supported input and returns a cograph_network.

- [`network_wrangling`](https://sonsoles.me/cograph/reference/network_wrangling.md)
  : Network Wrangling Verbs
- [`as_cograph()`](https://sonsoles.me/cograph/reference/as_cograph.md)
  [`to_cograph()`](https://sonsoles.me/cograph/reference/as_cograph.md)
  [`as.data.frame(`*`<cograph_network>`*`)`](https://sonsoles.me/cograph/reference/as_cograph.md)
  : Convert to Cograph Network
- [`filter_edges()`](https://sonsoles.me/cograph/reference/filter_edges.md)
  [`subset_edges()`](https://sonsoles.me/cograph/reference/filter_edges.md)
  : Filter Edges by Metadata
- [`filter_nodes()`](https://sonsoles.me/cograph/reference/filter_nodes.md)
  [`subset_nodes()`](https://sonsoles.me/cograph/reference/filter_nodes.md)
  : Filter Nodes by Metadata or Centrality
- [`select_nodes()`](https://sonsoles.me/cograph/reference/select_nodes.md)
  : Select Nodes
- [`select_edges()`](https://sonsoles.me/cograph/reference/select_edges.md)
  : Select Edges
- [`select_neighbors()`](https://sonsoles.me/cograph/reference/select_neighbors.md)
  : Select Node Neighbors (Ego Network)
- [`select_component()`](https://sonsoles.me/cograph/reference/select_component.md)
  : Select Connected Component
- [`select_top()`](https://sonsoles.me/cograph/reference/select_top.md)
  : Select Top N Nodes by Centrality
- [`select_bridges()`](https://sonsoles.me/cograph/reference/select_bridges.md)
  : Select Bridge Edges
- [`select_top_edges()`](https://sonsoles.me/cograph/reference/select_top_edges.md)
  : Select Top N Edges
- [`select_edges_involving()`](https://sonsoles.me/cograph/reference/select_edges_involving.md)
  : Select Edges Involving Nodes
- [`select_edges_between()`](https://sonsoles.me/cograph/reference/select_edges_between.md)
  : Select Edges Between Node Sets
- [`select_k_core()`](https://sonsoles.me/cograph/reference/select_k_core.md)
  : Select the k-Core of a Network
- [`split_components()`](https://sonsoles.me/cograph/reference/split_components.md)
  : Split a Network into Its Connected Components
- [`threshold_edges()`](https://sonsoles.me/cograph/reference/threshold_edges.md)
  : Threshold Edges by Weight, Count, Proportion or Density
- [`binarize()`](https://sonsoles.me/cograph/reference/binarize.md) :
  Binarize Edge Weights
- [`symmetrize()`](https://sonsoles.me/cograph/reference/symmetrize.md)
  : Symmetrize a Directed Network
- [`normalize_weights()`](https://sonsoles.me/cograph/reference/normalize_weights.md)
  : Normalize Edge Weights
- [`invert_weights()`](https://sonsoles.me/cograph/reference/invert_weights.md)
  : Invert Edge Weights (Similarity to Distance and Back)
- [`to_undirected()`](https://sonsoles.me/cograph/reference/to_undirected.md)
  : Convert a Directed Network to Undirected
- [`to_directed()`](https://sonsoles.me/cograph/reference/to_directed.md)
  : Convert an Undirected Network to Directed
- [`reverse_edges()`](https://sonsoles.me/cograph/reference/reverse_edges.md)
  : Reverse Edge Direction
- [`remove_isolates()`](https://sonsoles.me/cograph/reference/remove_isolates.md)
  : Remove Isolated Nodes
- [`contract_nodes()`](https://sonsoles.me/cograph/reference/contract_nodes.md)
  : Contract Nodes into Groups
- [`spanning_tree()`](https://sonsoles.me/cograph/reference/spanning_tree.md)
  : Minimum or Maximum Spanning Tree
- [`complement_network()`](https://sonsoles.me/cograph/reference/complement_network.md)
  : Complement of a Network
- [`reorder_nodes()`](https://sonsoles.me/cograph/reference/reorder_nodes.md)
  : Reorder the Nodes of a Network
- [`rename_nodes()`](https://sonsoles.me/cograph/reference/rename_nodes.md)
  : Rename Nodes
- [`add_nodes()`](https://sonsoles.me/cograph/reference/add_nodes.md) :
  Add Nodes to a Network
- [`remove_nodes()`](https://sonsoles.me/cograph/reference/remove_nodes.md)
  : Remove Nodes from a Network
- [`add_edges()`](https://sonsoles.me/cograph/reference/add_edges.md) :
  Add Edges to a Network
- [`remove_edges()`](https://sonsoles.me/cograph/reference/remove_edges.md)
  : Remove Edges from a Network
- [`mutate_nodes()`](https://sonsoles.me/cograph/reference/mutate_nodes.md)
  : Add or Change Node Attributes
- [`mutate_edges()`](https://sonsoles.me/cograph/reference/mutate_edges.md)
  : Add or Change Edge Attributes
- [`bind_networks()`](https://sonsoles.me/cograph/reference/bind_networks.md)
  : Combine Two Networks
- [`simplify()`](https://sonsoles.me/cograph/reference/simplify.md) :
  Simplify a Network

## Network functions

- [`cograph()`](https://sonsoles.me/cograph/reference/cograph.md) :
  Create a Network Visualization
- [`as_cograph()`](https://sonsoles.me/cograph/reference/as_cograph.md)
  [`to_cograph()`](https://sonsoles.me/cograph/reference/as_cograph.md)
  [`as.data.frame(`*`<cograph_network>`*`)`](https://sonsoles.me/cograph/reference/as_cograph.md)
  : Convert to Cograph Network
- [`get_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_labels()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_source()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_data()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_meta()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_layout()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_groups()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_groups()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`is_directed()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`n_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`n_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md) :
  Access and Modify a Cograph Network
- [`sn_edges()`](https://sonsoles.me/cograph/reference/sn_edges.md) :
  Set Edge Aesthetics
- [`sn_ggplot()`](https://sonsoles.me/cograph/reference/sn_ggplot.md) :
  Convert Network to ggplot2
- [`sn_nodes()`](https://sonsoles.me/cograph/reference/sn_nodes.md) :
  Set Node Aesthetics
- [`sn_save()`](https://sonsoles.me/cograph/reference/sn_save.md) : Save
  Network Visualization
- [`from_qgraph()`](https://sonsoles.me/cograph/reference/from_qgraph.md)
  : Convert a qgraph object to cograph parameters

## Palettes

- [`list_palettes()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_rainbow()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_colorblind()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_pastel()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_viridis()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_blues()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_reds()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_diverging()`](https://sonsoles.me/cograph/reference/palettes.md)
  : Color Palettes
- [`sn_palette()`](https://sonsoles.me/cograph/reference/sn_palette.md)
  : Apply Color Palette to Network

## Shapes

- [`register_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`get_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`list_shapes()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`register_svg_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`list_svg_shapes()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`unregister_svg_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  : Node Shapes

## Themes

- [`register_theme()`](https://sonsoles.me/cograph/reference/themes.md)
  [`get_theme()`](https://sonsoles.me/cograph/reference/themes.md)
  [`list_themes()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_classic()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_colorblind()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_gray()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_dark()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_minimal()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_viridis()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_nature()`](https://sonsoles.me/cograph/reference/themes.md)
  : Themes
- [`sn_theme()`](https://sonsoles.me/cograph/reference/sn_theme.md) :
  Apply Theme to Network

## Layouts

- [`register_layout()`](https://sonsoles.me/cograph/reference/layout_registry.md)
  [`get_layout()`](https://sonsoles.me/cograph/reference/layout_registry.md)
  [`list_layouts()`](https://sonsoles.me/cograph/reference/layout_registry.md)
  : Layout Registry
- [`get_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_labels()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_source()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_data()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_meta()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_layout()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_groups()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_groups()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`is_directed()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`n_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`n_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md) :
  Access and Modify a Cograph Network
- [`sn_layout()`](https://sonsoles.me/cograph/reference/sn_layout.md) :
  Apply Layout to Network
- [`layout_circle()`](https://sonsoles.me/cograph/reference/layout_circle.md)
  : Circular Layout
- [`layout_groups()`](https://sonsoles.me/cograph/reference/layout_groups.md)
  : Group-based Layout
- [`layout_oval()`](https://sonsoles.me/cograph/reference/layout_oval.md)
  : Oval Layout
- [`layout_spring()`](https://sonsoles.me/cograph/reference/layout_spring.md)
  : Fruchterman-Reingold Spring Layout
- [`layout_gephi_fr()`](https://sonsoles.me/cograph/reference/layout_gephi_fr.md)
  : Gephi Fruchterman-Reingold Layout

## Plotting analysis results

- [`plot(`*`<cograph_communities>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_core_periphery>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<tna_disparity>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.tna_disparity()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_degree_fit>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_motif_result>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_motifs()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_motif_analysis>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_motifs>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.tna_bootstrap()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_netobject_group()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_netobject_ml()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_net_bootstrap_group()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_net_stability()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.tna_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.group_tna_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_group_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_rich_club>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_vulnerability>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  : Plot Analysis Results

## Motif Analysis

- [`motif_census()`](https://sonsoles.me/cograph/reference/motif_census.md)
  : Network Motif Analysis
- [`motifs()`](https://sonsoles.me/cograph/reference/motifs.md)
  [`as.data.frame(`*`<cograph_motif_result>`*`)`](https://sonsoles.me/cograph/reference/motifs.md)
  : Network Motif Analysis
- [`extract_motifs()`](https://sonsoles.me/cograph/reference/extract_motifs.md)
  : Extract Motifs from Network Data
- [`extract_triads()`](https://sonsoles.me/cograph/reference/extract_triads.md)
  : Extract Triads with Node Labels
- [`triad_census()`](https://sonsoles.me/cograph/reference/triad_census.md)
  : Triad Census

## All Other Functions

- [`centrality()`](https://sonsoles.me/cograph/reference/centrality.md)
  : Calculate Network Centrality Measures
- [`centrality_access_information()`](https://sonsoles.me/cograph/reference/centrality_access_information.md)
  [`centrality_hide_information()`](https://sonsoles.me/cograph/reference/centrality_access_information.md)
  : Access and Hide Information
- [`centrality_adaptive_leaderrank()`](https://sonsoles.me/cograph/reference/centrality_adaptive_leaderrank.md)
  : Adaptive LeaderRank
- [`centrality_ahp()`](https://sonsoles.me/cograph/reference/centrality_ahp.md)
  : Analytic Hierarchy Process Centrality
- [`centrality_all_around()`](https://sonsoles.me/cograph/reference/centrality_all_around.md)
  : All-Around Score
- [`centrality_all_cycle_betweenness()`](https://sonsoles.me/cograph/reference/centrality_all_cycle_betweenness.md)
  : All Cycle Betweenness
- [`centrality_alpha()`](https://sonsoles.me/cograph/reference/centrality_alpha.md)
  : Alpha Centrality
- [`centrality_articlerank()`](https://sonsoles.me/cograph/reference/centrality_articlerank.md)
  : ArticleRank
- [`centrality_asp_centrality()`](https://sonsoles.me/cograph/reference/centrality_asp_centrality.md)
  : Average Shortest Path Centrality
- [`centrality_authority()`](https://sonsoles.me/cograph/reference/centrality_authority.md)
  [`centrality_hub()`](https://sonsoles.me/cograph/reference/centrality_authority.md)
  : HITS Authority and Hub Scores
- [`centrality_average_distance()`](https://sonsoles.me/cograph/reference/centrality_average_distance.md)
  : Average Distance
- [`centrality_barycenter()`](https://sonsoles.me/cograph/reference/centrality_barycenter.md)
  : Barycenter Centrality
- [`centrality_beta_measure()`](https://sonsoles.me/cograph/reference/centrality_beta_measure.md)
  : Beta Measure
- [`centrality_betweenness()`](https://sonsoles.me/cograph/reference/centrality_betweenness.md)
  : Betweenness Centrality
- [`centrality_biased_random_walk()`](https://sonsoles.me/cograph/reference/centrality_biased_random_walk.md)
  : Biased Random Walk Centrality
- [`centrality_bottleneck()`](https://sonsoles.me/cograph/reference/centrality_bottleneck.md)
  : Bottleneck Centrality
- [`centrality_bridging()`](https://sonsoles.me/cograph/reference/centrality_bridging.md)
  : Bridging Centrality
- [`centrality_bridging_capital()`](https://sonsoles.me/cograph/reference/centrality_bridging_capital.md)
  : Bridging Capital
- [`centrality_brokerage_coordinator()`](https://sonsoles.me/cograph/reference/centrality_brokerage_coordinator.md)
  : Coordinator Brokerage
- [`centrality_brokerage_gatekeeper()`](https://sonsoles.me/cograph/reference/centrality_brokerage_gatekeeper.md)
  : Gatekeeper Brokerage
- [`centrality_brokerage_itinerant()`](https://sonsoles.me/cograph/reference/centrality_brokerage_itinerant.md)
  : Itinerant Brokerage
- [`centrality_brokerage_liaison()`](https://sonsoles.me/cograph/reference/centrality_brokerage_liaison.md)
  : Liaison Brokerage
- [`centrality_brokerage_representative()`](https://sonsoles.me/cograph/reference/centrality_brokerage_representative.md)
  : Representative Brokerage
- [`centrality_cda()`](https://sonsoles.me/cograph/reference/centrality_cda.md)
  : Clustering Degree Algorithm
- [`centrality_centroid()`](https://sonsoles.me/cograph/reference/centrality_centroid.md)
  : Centroid Value
- [`centrality_classified_neighbors()`](https://sonsoles.me/cograph/reference/centrality_classified_neighbors.md)
  : Classified Neighbors Centrality
- [`centrality_closeness()`](https://sonsoles.me/cograph/reference/centrality_closeness.md)
  [`centrality_incloseness()`](https://sonsoles.me/cograph/reference/centrality_closeness.md)
  [`centrality_outcloseness()`](https://sonsoles.me/cograph/reference/centrality_closeness.md)
  : Closeness Centrality
- [`centrality_closeness_vitality()`](https://sonsoles.me/cograph/reference/centrality_closeness_vitality.md)
  : Closeness Vitality
- [`centrality_clusterrank()`](https://sonsoles.me/cograph/reference/centrality_clusterrank.md)
  : ClusterRank
- [`centrality_coleman_theil()`](https://sonsoles.me/cograph/reference/centrality_coleman_theil.md)
  : Coleman-Theil Hierarchy Index
- [`centrality_communicability()`](https://sonsoles.me/cograph/reference/centrality_communicability.md)
  : Communicability Centrality
- [`centrality_communicability_betweenness()`](https://sonsoles.me/cograph/reference/centrality_communicability_betweenness.md)
  : Communicability Betweenness
- [`centrality_community_based()`](https://sonsoles.me/cograph/reference/centrality_community_based.md)
  [`centrality_comm_centrality()`](https://sonsoles.me/cograph/reference/centrality_community_based.md)
  [`centrality_community_mediator()`](https://sonsoles.me/cograph/reference/centrality_community_based.md)
  : Community-Based Centralities
- [`centrality_community_hub_bridge()`](https://sonsoles.me/cograph/reference/centrality_community_hub_bridge.md)
  : Community Hub-Bridge Centrality
- [`centrality_con()`](https://sonsoles.me/cograph/reference/centrality_con.md)
  : Common Out-Neighbor Score
- [`centrality_constraint()`](https://sonsoles.me/cograph/reference/centrality_constraint.md)
  : Burt's Constraint
- [`centrality_controlrank()`](https://sonsoles.me/cograph/reference/centrality_controlrank.md)
  : ControlRank Centrality
- [`centrality_coreness()`](https://sonsoles.me/cograph/reference/centrality_coreness.md)
  : Coreness
- [`centrality_correlation_centrality()`](https://sonsoles.me/cograph/reference/centrality_correlation_centrality.md)
  : Correlation Centrality
- [`centrality_counting_betweenness()`](https://sonsoles.me/cograph/reference/centrality_counting_betweenness.md)
  : Counting Betweenness
- [`centrality_cross_clique()`](https://sonsoles.me/cograph/reference/centrality_cross_clique.md)
  : Cross-Clique Connectivity
- [`centrality_current_flow_betweenness()`](https://sonsoles.me/cograph/reference/centrality_current_flow_betweenness.md)
  : Current-Flow Betweenness
- [`centrality_current_flow_closeness()`](https://sonsoles.me/cograph/reference/centrality_current_flow_closeness.md)
  : Current-Flow Closeness
- [`centrality_dangalchev()`](https://sonsoles.me/cograph/reference/centrality_dangalchev.md)
  : Dangalchev Closeness
- [`centrality_dcc()`](https://sonsoles.me/cograph/reference/centrality_dcc.md)
  : Degree and Clustering Coefficient Centrality
- [`centrality_decay()`](https://sonsoles.me/cograph/reference/centrality_decay.md)
  : Decay Centrality
- [`centrality_degree()`](https://sonsoles.me/cograph/reference/centrality_degree.md)
  [`centrality_indegree()`](https://sonsoles.me/cograph/reference/centrality_degree.md)
  [`centrality_outdegree()`](https://sonsoles.me/cograph/reference/centrality_degree.md)
  : Degree Centrality
- [`centrality_degree_discount()`](https://sonsoles.me/cograph/reference/centrality_degree_discount.md)
  [`centrality_single_discount()`](https://sonsoles.me/cograph/reference/centrality_degree_discount.md)
  : DegreeDiscountIC and SingleDiscount
- [`centrality_density_centrality()`](https://sonsoles.me/cograph/reference/centrality_density_centrality.md)
  : Density Centrality
- [`centrality_diffusion()`](https://sonsoles.me/cograph/reference/centrality_diffusion.md)
  : Diffusion Centrality
- [`centrality_diffusion_centrality()`](https://sonsoles.me/cograph/reference/centrality_diffusion_centrality.md)
  : Diffusion Centrality
- [`centrality_dil()`](https://sonsoles.me/cograph/reference/centrality_dil.md)
  : Degree and Importance of Lines
- [`centrality_distance_entropy()`](https://sonsoles.me/cograph/reference/centrality_distance_entropy.md)
  : Distance Entropy
- [`centrality_diversity()`](https://sonsoles.me/cograph/reference/centrality_diversity.md)
  : Diversity Centrality
- [`centrality_dkgm()`](https://sonsoles.me/cograph/reference/centrality_dkgm.md)
  : DK-Based Gravity Model
- [`centrality_dmnc()`](https://sonsoles.me/cograph/reference/centrality_dmnc.md)
  : Density of Maximum Neighborhood Component
- [`centrality_dsc()`](https://sonsoles.me/cograph/reference/centrality_dsc.md)
  : Diversity-Strength Centrality
- [`centrality_dsr()`](https://sonsoles.me/cograph/reference/centrality_dsr.md)
  : Diversity-Strength Ranking
- [`centrality_dst()`](https://sonsoles.me/cograph/reference/centrality_dst.md)
  : Dynamical Spanning Tree Centrality
- [`centrality_dynamical_importance()`](https://sonsoles.me/cograph/reference/centrality_dynamical_importance.md)
  : Dynamical Importance
- [`centrality_dynamics_sensitive()`](https://sonsoles.me/cograph/reference/centrality_dynamics_sensitive.md)
  : Dynamics-Sensitive Centrality
- [`centrality_eccentricity()`](https://sonsoles.me/cograph/reference/centrality_eccentricity.md)
  [`centrality_ineccentricity()`](https://sonsoles.me/cograph/reference/centrality_eccentricity.md)
  [`centrality_outeccentricity()`](https://sonsoles.me/cograph/reference/centrality_eccentricity.md)
  : Eccentricity
- [`centrality_ecrm()`](https://sonsoles.me/cograph/reference/centrality_ecrm.md)
  : Extended Cluster Coefficient Ranking Measure
- [`centrality_edge_clustering()`](https://sonsoles.me/cograph/reference/centrality_edge_clustering.md)
  : Edge Clustering Coefficient Centrality
- [`centrality_edsr()`](https://sonsoles.me/cograph/reference/centrality_edsr.md)
  : Extended Diversity-Strength Ranking
- [`centrality_effective_size()`](https://sonsoles.me/cograph/reference/centrality_effective_size.md)
  : Effective Size
- [`centrality_egm()`](https://sonsoles.me/cograph/reference/centrality_egm.md)
  : Effective Gravity Model
- [`centrality_ehc()`](https://sonsoles.me/cograph/reference/centrality_ehc.md)
  : Extended H-Index Centrality
- [`centrality_ehcc()`](https://sonsoles.me/cograph/reference/centrality_ehcc.md)
  : Extended Hybrid Characteristic Centrality
- [`centrality_eigenvector()`](https://sonsoles.me/cograph/reference/centrality_eigenvector.md)
  : Eigenvector Centrality
- [`centrality_eikh()`](https://sonsoles.me/cograph/reference/centrality_eikh.md)
  : Extended Improved K-Shell Hybrid Method
- [`centrality_emi()`](https://sonsoles.me/cograph/reference/centrality_emi.md)
  : Entropy and Mutual Information Centrality
- [`centrality_entropy()`](https://sonsoles.me/cograph/reference/centrality_entropy.md)
  : Entropy Centrality
- [`centrality_entropy_gravity()`](https://sonsoles.me/cograph/reference/centrality_entropy_gravity.md)
  : Entropy-Based Gravity Model
- [`centrality_entropy_influence()`](https://sonsoles.me/cograph/reference/centrality_entropy_influence.md)
  : Entropy-Based Social Influence
- [`centrality_entropy_variation()`](https://sonsoles.me/cograph/reference/centrality_entropy_variation.md)
  : Entropy Variation
- [`centrality_erm()`](https://sonsoles.me/cograph/reference/centrality_erm.md)
  : Entropy-Based Ranking Measure
- [`centrality_eskh()`](https://sonsoles.me/cograph/reference/centrality_eskh.md)
  : Extended K-Shell Hybrid Method
- [`centrality_ewd()`](https://sonsoles.me/cograph/reference/centrality_ewd.md)
  : Extended RMD-Weighted Degree
- [`centrality_ewdc()`](https://sonsoles.me/cograph/reference/centrality_ewdc.md)
  : Extended Weight Degree Centrality
- [`centrality_exogenous()`](https://sonsoles.me/cograph/reference/centrality_exogenous.md)
  : Exogenous Centrality
- [`centrality_expected()`](https://sonsoles.me/cograph/reference/centrality_expected.md)
  : Expected Centrality
- [`centrality_expected_force()`](https://sonsoles.me/cograph/reference/centrality_expected_force.md)
  : Expected Force Centrality
- [`centrality_expected_influence_1()`](https://sonsoles.me/cograph/reference/centrality_expected_influence_1.md)
  : One-Step Expected Influence
- [`centrality_expected_influence_2()`](https://sonsoles.me/cograph/reference/centrality_expected_influence_2.md)
  : Two-Step Expected Influence
- [`centrality_extended_coreness()`](https://sonsoles.me/cograph/reference/centrality_extended_coreness.md)
  : Extended Neighborhood Coreness
- [`centrality_extended_gravity()`](https://sonsoles.me/cograph/reference/centrality_extended_gravity.md)
  : Extended Gravity Centrality
- [`centrality_extended_local_bridging()`](https://sonsoles.me/cograph/reference/centrality_extended_local_bridging.md)
  : Extended Local Bridging Centrality
- [`centrality_extended_mixed_gravity()`](https://sonsoles.me/cograph/reference/centrality_extended_mixed_gravity.md)
  : Extended Mixed Gravitational Centrality
- [`centrality_flow_betweenness()`](https://sonsoles.me/cograph/reference/centrality_flow_betweenness.md)
  : Flow Betweenness
- [`centrality_gateway()`](https://sonsoles.me/cograph/reference/centrality_gateway.md)
  : Gateway Coefficient
- [`centrality_generalized_closeness()`](https://sonsoles.me/cograph/reference/centrality_generalized_closeness.md)
  : Generalized Closeness
- [`centrality_gilschmidt()`](https://sonsoles.me/cograph/reference/centrality_gilschmidt.md)
  : Gil-Schmidt Power Index
- [`centrality_gin()`](https://sonsoles.me/cograph/reference/centrality_gin.md)
  : Global Importance of Nodes
- [`centrality_gli()`](https://sonsoles.me/cograph/reference/centrality_gli.md)
  : Global and Local Information Centrality
- [`centrality_global_structure()`](https://sonsoles.me/cograph/reference/centrality_global_structure.md)
  : Global Structure Model Centrality
- [`centrality_gls()`](https://sonsoles.me/cograph/reference/centrality_gls.md)
  : Global and Local Structure Centrality
- [`centrality_graph_regularization()`](https://sonsoles.me/cograph/reference/centrality_graph_regularization.md)
  : Graph Regularization Centrality
- [`centrality_gravity()`](https://sonsoles.me/cograph/reference/centrality_gravity.md)
  : Gravity Centrality
- [`centrality_harary()`](https://sonsoles.me/cograph/reference/centrality_harary.md)
  : Harary Centrality
- [`centrality_harmonic()`](https://sonsoles.me/cograph/reference/centrality_harmonic.md)
  [`centrality_inharmonic()`](https://sonsoles.me/cograph/reference/centrality_harmonic.md)
  [`centrality_outharmonic()`](https://sonsoles.me/cograph/reference/centrality_harmonic.md)
  : Harmonic Centrality
- [`centrality_hcc()`](https://sonsoles.me/cograph/reference/centrality_hcc.md)
  : Hybrid Characteristic Centrality
- [`centrality_heatmap()`](https://sonsoles.me/cograph/reference/centrality_heatmap.md)
  [`centrality_flow_coefficient()`](https://sonsoles.me/cograph/reference/centrality_heatmap.md)
  [`centrality_local_entropy()`](https://sonsoles.me/cograph/reference/centrality_heatmap.md)
  [`centrality_weighted_h_index()`](https://sonsoles.me/cograph/reference/centrality_heatmap.md)
  [`centrality_redundancy()`](https://sonsoles.me/cograph/reference/centrality_heatmap.md)
  : Heatmap, Flow Coefficient, Local Entropy, Weighted h-index and
  Redundancy
- [`centrality_hks()`](https://sonsoles.me/cograph/reference/centrality_hks.md)
  : Hierarchical k-Shell Centrality
- [`centrality_hubbell()`](https://sonsoles.me/cograph/reference/centrality_hubbell.md)
  : Hubbell Centrality
- [`centrality_hybrid()`](https://sonsoles.me/cograph/reference/centrality_hybrid.md)
  : Hybrid Centrality
- [`centrality_hybrid_degree()`](https://sonsoles.me/cograph/reference/centrality_hybrid_degree.md)
  : Hybrid Degree Centrality
- [`centrality_hybrid_global_structure()`](https://sonsoles.me/cograph/reference/centrality_hybrid_global_structure.md)
  : Hybrid Global Structure Model Centrality
- [`centrality_icentr()`](https://sonsoles.me/cograph/reference/centrality_icentr.md)
  : Icentr
- [`centrality_iec()`](https://sonsoles.me/cograph/reference/centrality_iec.md)
  : Immediate Effects Centrality
- [`centrality_iira()`](https://sonsoles.me/cograph/reference/centrality_iira.md)
  : Improved Iterative Resource Allocation
- [`centrality_ikh()`](https://sonsoles.me/cograph/reference/centrality_ikh.md)
  : Improved K-Shell Hybrid Method
- [`centrality_iksd()`](https://sonsoles.me/cograph/reference/centrality_iksd.md)
  : Improved k-shell Decomposition
- [`centrality_improved_closeness()`](https://sonsoles.me/cograph/reference/centrality_improved_closeness.md)
  : Improved Closeness Centrality
- [`centrality_improved_entropy()`](https://sonsoles.me/cograph/reference/centrality_improved_entropy.md)
  : Improved Entropy-Based Centrality
- [`centrality_improved_global_structure()`](https://sonsoles.me/cograph/reference/centrality_improved_global_structure.md)
  : Improved Global Structure Model Centrality
- [`centrality_influence_capability()`](https://sonsoles.me/cograph/reference/centrality_influence_capability.md)
  : Influence Capability
- [`centrality_information()`](https://sonsoles.me/cograph/reference/centrality_information.md)
  : Information Centrality
- [`centrality_ink()`](https://sonsoles.me/cograph/reference/centrality_ink.md)
  : Improved Neighbors' k-core
- [`centrality_integration()`](https://sonsoles.me/cograph/reference/centrality_integration.md)
  : Integration Centrality
- [`centrality_inward_accessibility()`](https://sonsoles.me/cograph/reference/centrality_inward_accessibility.md)
  : Inward Accessibility
- [`centrality_ira()`](https://sonsoles.me/cograph/reference/centrality_ira.md)
  : Iterative Resource Allocation
- [`centrality_katz()`](https://sonsoles.me/cograph/reference/centrality_katz.md)
  : Katz Centrality
- [`centrality_kdec()`](https://sonsoles.me/cograph/reference/centrality_kdec.md)
  : KDEC Centrality
- [`centrality_ked()`](https://sonsoles.me/cograph/reference/centrality_ked.md)
  : KED Centrality
- [`centrality_kreach()`](https://sonsoles.me/cograph/reference/centrality_kreach.md)
  : Geodesic K-Reach Centrality
- [`centrality_ks_if()`](https://sonsoles.me/cograph/reference/centrality_ks_if.md)
  : K-Shell Iteration Factor
- [`centrality_ksgc()`](https://sonsoles.me/cograph/reference/centrality_ksgc.md)
  : K-Shell Based Gravity Centrality
- [`centrality_ksh()`](https://sonsoles.me/cograph/reference/centrality_ksh.md)
  : K-Shell Hybrid Method
- [`centrality_lac()`](https://sonsoles.me/cograph/reference/centrality_lac.md)
  : Local Average Connectivity
- [`centrality_laplacian()`](https://sonsoles.me/cograph/reference/centrality_laplacian.md)
  : Laplacian Centrality
- [`centrality_leaderrank()`](https://sonsoles.me/cograph/reference/centrality_leaderrank.md)
  : LeaderRank Centrality
- [`centrality_length_scaled_betweenness()`](https://sonsoles.me/cograph/reference/centrality_length_scaled_betweenness.md)
  [`centrality_delta_betweenness()`](https://sonsoles.me/cograph/reference/centrality_length_scaled_betweenness.md)
  [`centrality_ego_betweenness()`](https://sonsoles.me/cograph/reference/centrality_length_scaled_betweenness.md)
  [`centrality_delta_closeness()`](https://sonsoles.me/cograph/reference/centrality_length_scaled_betweenness.md)
  : Length-Scaled, Delta and Ego Betweenness, and Delta Closeness
- [`centrality_leverage()`](https://sonsoles.me/cograph/reference/centrality_leverage.md)
  : Leverage Centrality
- [`centrality_lgc()`](https://sonsoles.me/cograph/reference/centrality_lgc.md)
  : Laplacian Gravity Centrality
- [`centrality_lhc()`](https://sonsoles.me/cograph/reference/centrality_lhc.md)
  : Lhc Index
- [`centrality_lin()`](https://sonsoles.me/cograph/reference/centrality_lin.md)
  : Lin Centrality
- [`centrality_linerank()`](https://sonsoles.me/cograph/reference/centrality_linerank.md)
  : LineRank Centrality
- [`centrality_lnc()`](https://sonsoles.me/cograph/reference/centrality_lnc.md)
  : Local Neighbor Contribution Centrality
- [`centrality_load()`](https://sonsoles.me/cograph/reference/centrality_load.md)
  : Load Centrality
- [`centrality_lobby()`](https://sonsoles.me/cograph/reference/centrality_lobby.md)
  : Lobby Index
- [`centrality_local_bridging()`](https://sonsoles.me/cograph/reference/centrality_local_bridging.md)
  : Local Bridging Centrality
- [`centrality_local_dimension()`](https://sonsoles.me/cograph/reference/centrality_local_dimension.md)
  : Local Dimension
- [`centrality_local_dimension_fixed()`](https://sonsoles.me/cograph/reference/centrality_local_dimension_fixed.md)
  [`centrality_fuzzy_local_dimension()`](https://sonsoles.me/cograph/reference/centrality_local_dimension_fixed.md)
  [`centrality_local_volume_dimension()`](https://sonsoles.me/cograph/reference/centrality_local_dimension_fixed.md)
  : Fixed-Radius, Fuzzy and Volume Local Dimensions
- [`centrality_local_efficiency()`](https://sonsoles.me/cograph/reference/centrality_local_efficiency.md)
  [`centrality_s_core()`](https://sonsoles.me/cograph/reference/centrality_local_efficiency.md)
  [`centrality_fragmentation()`](https://sonsoles.me/cograph/reference/centrality_local_efficiency.md)
  [`centrality_kpath()`](https://sonsoles.me/cograph/reference/centrality_local_efficiency.md)
  [`centrality_epc()`](https://sonsoles.me/cograph/reference/centrality_local_efficiency.md)
  : Local Efficiency, s-Core, Fragmentation, k-Path and EPC
- [`centrality_local_information_dimension()`](https://sonsoles.me/cograph/reference/centrality_local_information_dimension.md)
  : Local Information Dimensionality
- [`centrality_localized_bridging()`](https://sonsoles.me/cograph/reference/centrality_localized_bridging.md)
  : Localized Bridging Centrality
- [`centrality_lric_max()`](https://sonsoles.me/cograph/reference/centrality_lric_max.md)
  : Long-Range Interaction Centrality (Maximal Path)
- [`centrality_lsc()`](https://sonsoles.me/cograph/reference/centrality_lsc.md)
  : Local Structural Centrality
- [`centrality_m_centrality()`](https://sonsoles.me/cograph/reference/centrality_m_centrality.md)
  : M-Centrality
- [`centrality_malatya()`](https://sonsoles.me/cograph/reference/centrality_malatya.md)
  : Malatya Centrality
- [`centrality_map_equation()`](https://sonsoles.me/cograph/reference/centrality_map_equation.md)
  : Map Equation Centrality
- [`centrality_mapping_entropy()`](https://sonsoles.me/cograph/reference/centrality_mapping_entropy.md)
  : Mapping Entropy
- [`centrality_mapping_entropy_betweenness()`](https://sonsoles.me/cograph/reference/centrality_mapping_entropy_betweenness.md)
  : Mapping Entropy Betweenness
- [`centrality_markov()`](https://sonsoles.me/cograph/reference/centrality_markov.md)
  : Markov Centrality
- [`centrality_mcc()`](https://sonsoles.me/cograph/reference/centrality_mcc.md)
  : Maximal Clique Centrality
- [`centrality_mcde()`](https://sonsoles.me/cograph/reference/centrality_mcde.md)
  : Mixed Core, Degree and Entropy
- [`centrality_mcdwe()`](https://sonsoles.me/cograph/reference/centrality_mcdwe.md)
  : Mixed Core, Degree and Weighted Entropy
- [`centrality_mcgm()`](https://sonsoles.me/cograph/reference/centrality_mcgm.md)
  : Multi-Characteristics Gravity Model Centrality
- [`centrality_mcsde()`](https://sonsoles.me/cograph/reference/centrality_mcsde.md)
  : Mixed Core, Semi-Local Degree and Entropy
- [`centrality_mcsdwe()`](https://sonsoles.me/cograph/reference/centrality_mcsdwe.md)
  : Mixed Core, Semi-Local Degree and Weighted Entropy
- [`centrality_mec()`](https://sonsoles.me/cograph/reference/centrality_mec.md)
  : Mediative Effects Centrality
- [`centrality_mixed_gravity()`](https://sonsoles.me/cograph/reference/centrality_mixed_gravity.md)
  : Mixed Gravitational Centrality
- [`centrality_mlc()`](https://sonsoles.me/cograph/reference/centrality_mlc.md)
  : Modified Local Centrality
- [`centrality_mnc()`](https://sonsoles.me/cograph/reference/centrality_mnc.md)
  : Maximum Neighborhood Component
- [`centrality_modified_expected_force()`](https://sonsoles.me/cograph/reference/centrality_modified_expected_force.md)
  : Modified Expected Force Centrality
- [`centrality_modularity_vitality()`](https://sonsoles.me/cograph/reference/centrality_modularity_vitality.md)
  : Modularity Vitality
- [`centrality_mu_pci()`](https://sonsoles.me/cograph/reference/centrality_mu_pci.md)
  : Mu-Power Community Index
- [`centrality_multi_evidence()`](https://sonsoles.me/cograph/reference/centrality_multi_evidence.md)
  : Multi-Evidence Centrality
- [`centrality_ncvoterank()`](https://sonsoles.me/cograph/reference/centrality_ncvoterank.md)
  : NCVoteRank
- [`centrality_neighbor_distance()`](https://sonsoles.me/cograph/reference/centrality_neighbor_distance.md)
  : Neighborhood Centrality
- [`centrality_neighborhood_connectivity()`](https://sonsoles.me/cograph/reference/centrality_neighborhood_connectivity.md)
  : Neighborhood Connectivity
- [`centrality_niccm()`](https://sonsoles.me/cograph/reference/centrality_niccm.md)
  : Node Importance by the Contribution Correlation Matrix
- [`centrality_niem()`](https://sonsoles.me/cograph/reference/centrality_niem.md)
  : Node Importance Evaluation Matrix Centrality
- [`centrality_ninl()`](https://sonsoles.me/cograph/reference/centrality_ninl.md)
  : Node and Neighbor Layer Information Centrality
- [`centrality_nl()`](https://sonsoles.me/cograph/reference/centrality_nl.md)
  : NL Centrality
- [`centrality_node_contraction()`](https://sonsoles.me/cograph/reference/centrality_node_contraction.md)
  [`centrality_node_contraction_improved()`](https://sonsoles.me/cograph/reference/centrality_node_contraction.md)
  : Node Contraction Centrality
- [`centrality_nwrank()`](https://sonsoles.me/cograph/reference/centrality_nwrank.md)
  : NWRank
- [`centrality_pagerank()`](https://sonsoles.me/cograph/reference/centrality_pagerank.md)
  : PageRank Centrality
- [`centrality_pairwisedis()`](https://sonsoles.me/cograph/reference/centrality_pairwisedis.md)
  : Pairwise Disconnectivity
- [`centrality_participation()`](https://sonsoles.me/cograph/reference/centrality_participation.md)
  : Participation Coefficient
- [`centrality_path_transfer()`](https://sonsoles.me/cograph/reference/centrality_path_transfer.md)
  : Path-Transfer Centrality
- [`centrality_percolation()`](https://sonsoles.me/cograph/reference/centrality_percolation.md)
  : Percolation Centrality
- [`centrality_physarum_spreader()`](https://sonsoles.me/cograph/reference/centrality_physarum_spreader.md)
  : PhysarumSpreader
- [`centrality_power()`](https://sonsoles.me/cograph/reference/centrality_power.md)
  : Bonacich Power Centrality
- [`centrality_prestige_domain()`](https://sonsoles.me/cograph/reference/centrality_prestige_domain.md)
  : Domain Prestige
- [`centrality_prestige_domain_proximity()`](https://sonsoles.me/cograph/reference/centrality_prestige_domain_proximity.md)
  : Domain Proximity Prestige
- [`centrality_profitleader()`](https://sonsoles.me/cograph/reference/centrality_profitleader.md)
  : ProfitLeader
- [`centrality_proximal_betweenness()`](https://sonsoles.me/cograph/reference/centrality_proximal_betweenness.md)
  : Proximal Betweenness Centrality
- [`centrality_radiality()`](https://sonsoles.me/cograph/reference/centrality_radiality.md)
  : Radiality Centrality
- [`centrality_random_walk()`](https://sonsoles.me/cograph/reference/centrality_random_walk.md)
  : Random Walk Centrality
- [`centrality_random_walk_decay()`](https://sonsoles.me/cograph/reference/centrality_random_walk_decay.md)
  : Random Walk Decay Centrality
- [`centrality_rcfb()`](https://sonsoles.me/cograph/reference/centrality_rcfb.md)
  : Resized Current-Flow Betweenness
- [`centrality_reaching_local()`](https://sonsoles.me/cograph/reference/centrality_reaching_local.md)
  : Local Reaching Centrality
- [`centrality_relative_entropy()`](https://sonsoles.me/cograph/reference/centrality_relative_entropy.md)
  : Relative-Entropy Integrated Evaluation
- [`centrality_residual_closeness()`](https://sonsoles.me/cograph/reference/centrality_residual_closeness.md)
  : Residual Closeness Centrality
- [`centrality_resistance_curvature()`](https://sonsoles.me/cograph/reference/centrality_resistance_curvature.md)
  : Resistance Curvature
- [`centrality_rsp_betweenness()`](https://sonsoles.me/cograph/reference/centrality_rsp_betweenness.md)
  : Randomized Shortest Paths Betweenness Centrality
- [`centrality_rumor()`](https://sonsoles.me/cograph/reference/centrality_rumor.md)
  : Rumor Centrality
- [`centrality_s_shell()`](https://sonsoles.me/cograph/reference/centrality_s_shell.md)
  : s-shell Index
- [`centrality_salsa()`](https://sonsoles.me/cograph/reference/centrality_salsa.md)
  : SALSA Authority Centrality
- [`centrality_semi_ia()`](https://sonsoles.me/cograph/reference/centrality_semi_ia.md)
  : Semi-Local Iterative Algorithm
- [`centrality_semilocal()`](https://sonsoles.me/cograph/reference/centrality_semilocal.md)
  : Semi-Local Centrality
- [`centrality_shapley_game1()`](https://sonsoles.me/cograph/reference/centrality_shapley_game1.md)
  [`centrality_shapley_game2()`](https://sonsoles.me/cograph/reference/centrality_shapley_game1.md)
  [`centrality_shapley_game3()`](https://sonsoles.me/cograph/reference/centrality_shapley_game1.md)
  : Shapley Value Centrality
- [`centrality_shell_clustering()`](https://sonsoles.me/cograph/reference/centrality_shell_clustering.md)
  : Shell Clustering Coefficient
- [`centrality_spectralrank()`](https://sonsoles.me/cograph/reference/centrality_spectralrank.md)
  : SpectralRank Centrality
- [`centrality_spreading_probability()`](https://sonsoles.me/cograph/reference/centrality_spreading_probability.md)
  : Spreading Probability Centrality
- [`centrality_strength()`](https://sonsoles.me/cograph/reference/centrality_strength.md)
  [`centrality_instrength()`](https://sonsoles.me/cograph/reference/centrality_strength.md)
  [`centrality_outstrength()`](https://sonsoles.me/cograph/reference/centrality_strength.md)
  : Strength Centrality
- [`centrality_stress()`](https://sonsoles.me/cograph/reference/centrality_stress.md)
  : Stress Centrality
- [`centrality_subgraph()`](https://sonsoles.me/cograph/reference/centrality_subgraph.md)
  : Subgraph Centrality
- [`centrality_synthesize()`](https://sonsoles.me/cograph/reference/centrality_synthesize.md)
  : Synthesize Centrality
- [`centrality_tec()`](https://sonsoles.me/cograph/reference/centrality_tec.md)
  : Total Effects Centrality
- [`centrality_topological_coefficient()`](https://sonsoles.me/cograph/reference/centrality_topological_coefficient.md)
  : Topological Coefficient
- [`centrality_topsis()`](https://sonsoles.me/cograph/reference/centrality_topsis.md)
  : TOPSIS Centrality
- [`centrality_topsis_re()`](https://sonsoles.me/cograph/reference/centrality_topsis_re.md)
  : TOPSIS Relative-Entropy Centrality
- [`centrality_transitivity()`](https://sonsoles.me/cograph/reference/centrality_transitivity.md)
  : Local Transitivity
- [`centrality_transportation()`](https://sonsoles.me/cograph/reference/centrality_transportation.md)
  : Transportation Centrality
- [`centrality_truss()`](https://sonsoles.me/cograph/reference/centrality_truss.md)
  [`centrality_mdd()`](https://sonsoles.me/cograph/reference/centrality_truss.md)
  [`centrality_bridging_coefficient()`](https://sonsoles.me/cograph/reference/centrality_truss.md)
  [`centrality_godfather()`](https://sonsoles.me/cograph/reference/centrality_truss.md)
  [`centrality_support()`](https://sonsoles.me/cograph/reference/centrality_truss.md)
  : Truss, Mixed-Degree Decomposition, Bridging Coefficient, Godfather
  and Support
- [`centrality_trust_pagerank()`](https://sonsoles.me/cograph/reference/centrality_trust_pagerank.md)
  : Trust-PageRank
- [`centrality_two_way_rw()`](https://sonsoles.me/cograph/reference/centrality_two_way_rw.md)
  : Two-Way Random Walk Betweenness
- [`centrality_volume()`](https://sonsoles.me/cograph/reference/centrality_volume.md)
  : Volume Centrality
- [`centrality_voterank()`](https://sonsoles.me/cograph/reference/centrality_voterank.md)
  : VoteRank Centrality
- [`centrality_wd()`](https://sonsoles.me/cograph/reference/centrality_wd.md)
  : RMD-Weighted Degree
- [`centrality_wdc()`](https://sonsoles.me/cograph/reference/centrality_wdc.md)
  : Weight Degree Centrality
- [`centrality_weight_neighborhood()`](https://sonsoles.me/cograph/reference/centrality_weight_neighborhood.md)
  : Weight Neighborhood Centrality
- [`centrality_weighted_kshell()`](https://sonsoles.me/cograph/reference/centrality_weighted_kshell.md)
  [`centrality_renewed_coreness()`](https://sonsoles.me/cograph/reference/centrality_weighted_kshell.md)
  [`centrality_geodesic_kpath()`](https://sonsoles.me/cograph/reference/centrality_weighted_kshell.md)
  : Weighted k-shell, Renewed Coreness and Geodesic k-path
- [`centrality_weighted_leaderrank()`](https://sonsoles.me/cograph/reference/centrality_weighted_leaderrank.md)
  : Weighted LeaderRank
- [`centrality_wfca()`](https://sonsoles.me/cograph/reference/centrality_wfca.md)
  : Weighted Formal Concept Analysis Centrality
- [`centrality_wgravity()`](https://sonsoles.me/cograph/reference/centrality_wgravity.md)
  : Weighted Gravity Model
- [`centrality_wiener()`](https://sonsoles.me/cograph/reference/centrality_wiener.md)
  : Wiener Index Centrality
- [`centrality_within_module_z()`](https://sonsoles.me/cograph/reference/centrality_within_module_z.md)
  : Within-Module Degree Z-Score
- [`centrality_wksd()`](https://sonsoles.me/cograph/reference/centrality_wksd.md)
  : Weighted K-Shell Degree Neighborhood
- [`centrality_wksdn()`](https://sonsoles.me/cograph/reference/centrality_wksdn.md)
  : Weighted k-shell Degree Neighborhood Centrality
- [`centrality_wvoterank()`](https://sonsoles.me/cograph/reference/centrality_wvoterank.md)
  [`centrality_enrenew()`](https://sonsoles.me/cograph/reference/centrality_wvoterank.md)
  [`centrality_voterank_plus()`](https://sonsoles.me/cograph/reference/centrality_wvoterank.md)
  : WVoteRank, EnRenew and VoteRank++
- [`centrality_x_degree()`](https://sonsoles.me/cograph/reference/centrality_x_degree.md)
  : X-Degree Centrality
- [`centrality_x_nonbacktracking()`](https://sonsoles.me/cograph/reference/centrality_x_nonbacktracking.md)
  : X-Nonbacktracking Centrality
- [`community_consensus()`](https://sonsoles.me/cograph/reference/community_consensus.md)
  [`com_consensus()`](https://sonsoles.me/cograph/reference/community_consensus.md)
  : Consensus Community Detection
- [`community_edge_betweenness()`](https://sonsoles.me/cograph/reference/community_edge_betweenness.md)
  [`com_eb()`](https://sonsoles.me/cograph/reference/community_edge_betweenness.md)
  : Edge Betweenness Community Detection
- [`community_fast_greedy()`](https://sonsoles.me/cograph/reference/community_fast_greedy.md)
  [`com_fg()`](https://sonsoles.me/cograph/reference/community_fast_greedy.md)
  : Fast Greedy Community Detection
- [`community_fluid()`](https://sonsoles.me/cograph/reference/community_fluid.md)
  [`com_fl()`](https://sonsoles.me/cograph/reference/community_fluid.md)
  : Fluid Communities Detection
- [`community_infomap()`](https://sonsoles.me/cograph/reference/community_infomap.md)
  [`com_im()`](https://sonsoles.me/cograph/reference/community_infomap.md)
  : Infomap Community Detection
- [`community_label_propagation()`](https://sonsoles.me/cograph/reference/community_label_propagation.md)
  [`com_lp()`](https://sonsoles.me/cograph/reference/community_label_propagation.md)
  : Label Propagation Community Detection
- [`community_leading_eigenvector()`](https://sonsoles.me/cograph/reference/community_leading_eigenvector.md)
  [`com_le()`](https://sonsoles.me/cograph/reference/community_leading_eigenvector.md)
  : Leading Eigenvector Community Detection
- [`community_leiden()`](https://sonsoles.me/cograph/reference/community_leiden.md)
  [`com_ld()`](https://sonsoles.me/cograph/reference/community_leiden.md)
  : Leiden Community Detection
- [`community_louvain()`](https://sonsoles.me/cograph/reference/community_louvain.md)
  [`com_lv()`](https://sonsoles.me/cograph/reference/community_louvain.md)
  : Louvain Community Detection
- [`community_optimal()`](https://sonsoles.me/cograph/reference/community_optimal.md)
  [`com_op()`](https://sonsoles.me/cograph/reference/community_optimal.md)
  : Optimal Community Detection
- [`community_sizes()`](https://sonsoles.me/cograph/reference/community_sizes.md)
  : Get Community Sizes
- [`community_spinglass()`](https://sonsoles.me/cograph/reference/community_spinglass.md)
  [`com_sg()`](https://sonsoles.me/cograph/reference/community_spinglass.md)
  : Spinglass Community Detection
- [`community_walktrap()`](https://sonsoles.me/cograph/reference/community_walktrap.md)
  [`com_wt()`](https://sonsoles.me/cograph/reference/community_walktrap.md)
  : Walktrap Community Detection
- [`select_bridges()`](https://sonsoles.me/cograph/reference/select_bridges.md)
  : Select Bridge Edges
- [`select_component()`](https://sonsoles.me/cograph/reference/select_component.md)
  : Select Connected Component
- [`select_edges()`](https://sonsoles.me/cograph/reference/select_edges.md)
  : Select Edges
- [`select_edges_between()`](https://sonsoles.me/cograph/reference/select_edges_between.md)
  : Select Edges Between Node Sets
- [`select_edges_involving()`](https://sonsoles.me/cograph/reference/select_edges_involving.md)
  : Select Edges Involving Nodes
- [`select_k_core()`](https://sonsoles.me/cograph/reference/select_k_core.md)
  : Select the k-Core of a Network
- [`select_neighbors()`](https://sonsoles.me/cograph/reference/select_neighbors.md)
  : Select Node Neighbors (Ego Network)
- [`select_nodes()`](https://sonsoles.me/cograph/reference/select_nodes.md)
  : Select Nodes
- [`select_top()`](https://sonsoles.me/cograph/reference/select_top.md)
  : Select Top N Nodes by Centrality
- [`select_top_edges()`](https://sonsoles.me/cograph/reference/select_top_edges.md)
  : Select Top N Edges
- [`filter_edges()`](https://sonsoles.me/cograph/reference/filter_edges.md)
  [`subset_edges()`](https://sonsoles.me/cograph/reference/filter_edges.md)
  : Filter Edges by Metadata
- [`filter_nodes()`](https://sonsoles.me/cograph/reference/filter_nodes.md)
  [`subset_nodes()`](https://sonsoles.me/cograph/reference/filter_nodes.md)
  : Filter Nodes by Metadata or Centrality
- [`network_bridges()`](https://sonsoles.me/cograph/reference/network_bridges.md)
  : Bridge Edges
- [`network_clique_size()`](https://sonsoles.me/cograph/reference/network_clique_size.md)
  : Largest Clique Size
- [`network_cut_vertices()`](https://sonsoles.me/cograph/reference/network_cut_vertices.md)
  : Cut Vertices (Articulation Points)
- [`network_girth()`](https://sonsoles.me/cograph/reference/network_girth.md)
  : Network Girth (Shortest Cycle Length)
- [`network_global_efficiency()`](https://sonsoles.me/cograph/reference/network_global_efficiency.md)
  : Global Efficiency
- [`network_local_efficiency()`](https://sonsoles.me/cograph/reference/network_local_efficiency.md)
  : Local Efficiency
- [`network_radius()`](https://sonsoles.me/cograph/reference/network_radius.md)
  : Network Radius
- [`network_rich_club()`](https://sonsoles.me/cograph/reference/network_rich_club.md)
  : Rich Club Coefficient
- [`network_small_world()`](https://sonsoles.me/cograph/reference/network_small_world.md)
  : Small-World Coefficient (Sigma)
- [`network_summary()`](https://sonsoles.me/cograph/reference/network_summary.md)
  : Network-Level Summary Statistics
- [`network_vertex_connectivity()`](https://sonsoles.me/cograph/reference/network_vertex_connectivity.md)
  : Network Vertex Connectivity
- [`network_wrangling`](https://sonsoles.me/cograph/reference/network_wrangling.md)
  : Network Wrangling Verbs
- [`as_cograph()`](https://sonsoles.me/cograph/reference/as_cograph.md)
  [`to_cograph()`](https://sonsoles.me/cograph/reference/as_cograph.md)
  [`as.data.frame(`*`<cograph_network>`*`)`](https://sonsoles.me/cograph/reference/as_cograph.md)
  : Convert to Cograph Network
- [`to_data_frame()`](https://sonsoles.me/cograph/reference/to_data_frame.md)
  [`to_df()`](https://sonsoles.me/cograph/reference/to_data_frame.md) :
  Export Network as Edge List Data Frame
- [`to_directed()`](https://sonsoles.me/cograph/reference/to_directed.md)
  : Convert an Undirected Network to Directed
- [`to_igraph()`](https://sonsoles.me/cograph/reference/to_igraph.md) :
  Convert Network to igraph Object
- [`to_matrix()`](https://sonsoles.me/cograph/reference/to_matrix.md) :
  Convert Network to Adjacency Matrix
- [`to_network()`](https://sonsoles.me/cograph/reference/to_network.md)
  : Convert Network to statnet network Object
- [`to_undirected()`](https://sonsoles.me/cograph/reference/to_undirected.md)
  : Convert a Directed Network to Undirected
- [`plot(`*`<cograph_communities>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_core_periphery>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<tna_disparity>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.tna_disparity()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_degree_fit>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_motif_result>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_motifs()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_motif_analysis>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_motifs>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.tna_bootstrap()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_netobject_group()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_netobject_ml()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_net_bootstrap_group()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_net_stability()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.tna_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`splot.group_tna_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot_group_permutation()`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_rich_club>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  [`plot(`*`<cograph_vulnerability>`*`)`](https://sonsoles.me/cograph/reference/plot-results.md)
  : Plot Analysis Results
- [`plot_alluvial()`](https://sonsoles.me/cograph/reference/plot_alluvial.md)
  : Plot Alluvial Diagram
- [`plot_bootstrap_forest()`](https://sonsoles.me/cograph/reference/plot_bootstrap_forest.md)
  : Forest Plot for Bootstrap Network Results
- [`plot_centrality()`](https://sonsoles.me/cograph/reference/plot_centrality.md)
  : Plot Centrality
- [`plot_centrality_compare()`](https://sonsoles.me/cograph/reference/plot_centrality_compare.md)
  : Plot Centrality Comparison
- [`plot_centrality_distribution()`](https://sonsoles.me/cograph/reference/plot_centrality_distribution.md)
  : Plot Centrality Distribution
- [`plot_centrality_heatmap()`](https://sonsoles.me/cograph/reference/plot_centrality_heatmap.md)
  : Plot Centrality Heatmap
- [`plot_chord()`](https://sonsoles.me/cograph/reference/plot_chord.md)
  : Chord Diagram
- [`plot_compare()`](https://sonsoles.me/cograph/reference/plot_compare.md)
  : Plot Network Difference (alias of plot_difference)
- [`plot_comparison_heatmap()`](https://sonsoles.me/cograph/reference/plot_comparison_heatmap.md)
  : Plot Comparison Heatmap
- [`plot_degree_correlation()`](https://sonsoles.me/cograph/reference/plot_degree_correlation.md)
  : Plot Degree-Degree Correlation
- [`plot_difference()`](https://sonsoles.me/cograph/reference/plot_difference.md)
  : Plot Network Difference
- [`plot_edge_diff_forest()`](https://sonsoles.me/cograph/reference/plot_edge_diff_forest.md)
  : Forest Plot for Bootstrap Edge Differences
- [`plot_edge_weights()`](https://sonsoles.me/cograph/reference/plot_edge_weights.md)
  : Plot Edge Weight Distribution
- [`plot_heatmap()`](https://sonsoles.me/cograph/reference/plot_heatmap.md)
  : Plot Network as Heatmap
- [`plot_htna()`](https://sonsoles.me/cograph/reference/plot_htna.md)
  [`htna()`](https://sonsoles.me/cograph/reference/plot_htna.md) : Plot
  Heterogeneous TNA Network (Multi-Group Layout)
- [`plot_mcml()`](https://sonsoles.me/cograph/reference/plot_mcml.md) :
  Plot Multi-Cluster Multi-Layer Network
- [`plot_mixed_network()`](https://sonsoles.me/cograph/reference/plot_mixed_network.md)
  : Plot Mixed Network
- [`plot_ml_heatmap()`](https://sonsoles.me/cograph/reference/plot_ml_heatmap.md)
  : Multilayer Network Heatmap
- [`plot_mlna()`](https://sonsoles.me/cograph/reference/plot_mlna.md)
  [`mlna()`](https://sonsoles.me/cograph/reference/plot_mlna.md) :
  Multilevel Network Visualization
- [`plot_mtna()`](https://sonsoles.me/cograph/reference/plot_mtna.md)
  [`mtna()`](https://sonsoles.me/cograph/reference/plot_mtna.md) :
  Multi-Cluster TNA Network Plot
- [`plot_network_evolution()`](https://sonsoles.me/cograph/reference/plot_network_evolution.md)
  : Plot Network Evolution (Small Multiples)
- [`plot_robustness()`](https://sonsoles.me/cograph/reference/plot_robustness.md)
  : Plot Network Robustness
- [`plot_simplicial()`](https://sonsoles.me/cograph/reference/plot_simplicial.md)
  : Simplicial Complex Visualization
- [`plot_temporal()`](https://sonsoles.me/cograph/reference/plot_temporal.md)
  : Temporal Network Prism (3D Glass Box)
- [`plot_tna()`](https://sonsoles.me/cograph/reference/plot_tna.md)
  [`tplot()`](https://sonsoles.me/cograph/reference/plot_tna.md) :
  TNA-Style Network Plot (qgraph Compatible)
- [`plot_trajectories()`](https://sonsoles.me/cograph/reference/plot_trajectories.md)
  : Plot Individual Trajectories
- [`plot_transitions()`](https://sonsoles.me/cograph/reference/plot_transitions.md)
  : Plot Transitions Between States
- [`CographLayout`](https://sonsoles.me/cograph/reference/CographLayout.md)
  : CographLayout R6 Class
- [`CographNetwork`](https://sonsoles.me/cograph/reference/CographNetwork.md)
  : CographNetwork R6 Class
- [`CographTheme`](https://sonsoles.me/cograph/reference/CographTheme.md)
  : CographTheme R6 Class
- [`aggregate_layers()`](https://sonsoles.me/cograph/reference/aggregate_layers.md)
  [`lagg()`](https://sonsoles.me/cograph/reference/aggregate_layers.md)
  : Aggregate Layers
- [`aggregate_weights()`](https://sonsoles.me/cograph/reference/aggregate_weights.md)
  [`wagg()`](https://sonsoles.me/cograph/reference/aggregate_weights.md)
  : Aggregate Edge Weights
- [`cluster_quality()`](https://sonsoles.me/cograph/reference/cluster_quality.md)
  [`cqual()`](https://sonsoles.me/cograph/reference/cluster_quality.md)
  : Cluster Quality Metrics
- [`csum()`](https://sonsoles.me/cograph/reference/csum.md) : Cluster
  Summary Statistics
- [`summarize_clusters()`](https://sonsoles.me/cograph/reference/summarize_clusters.md)
  : Build MCML from Raw Transition Data
- [`cograph-package`](https://sonsoles.me/cograph/reference/cograph-package.md)
  : cograph: Analysis and Visualization of Complex Networks
- [`color_communities()`](https://sonsoles.me/cograph/reference/color_communities.md)
  : Color Nodes by Community
- [`communities()`](https://sonsoles.me/cograph/reference/communities.md)
  : Community Detection
- [`compare_communities()`](https://sonsoles.me/cograph/reference/compare_communities.md)
  : Compare Community Structures
- [`degree_distribution()`](https://sonsoles.me/cograph/reference/degree_distribution.md)
  : Degree Distribution Visualization
- [`detect_communities()`](https://sonsoles.me/cograph/reference/detect_communities.md)
  : Detect Communities in a Network
- [`edge_centrality()`](https://sonsoles.me/cograph/reference/edge_centrality.md)
  [`edge_betweenness()`](https://sonsoles.me/cograph/reference/edge_centrality.md)
  : Calculate Edge Centrality Measures
- [`get_edge_list()`](https://sonsoles.me/cograph/reference/get_edge_list.md)
  : Extract Raw Edge List from TNA Model
- [`get_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_labels()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_source()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_data()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_meta()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_layout()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`set_groups()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`get_groups()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`is_directed()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`n_nodes()`](https://sonsoles.me/cograph/reference/get_nodes.md)
  [`n_edges()`](https://sonsoles.me/cograph/reference/get_nodes.md) :
  Access and Modify a Cograph Network
- [`register_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`get_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`list_shapes()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`register_svg_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`list_svg_shapes()`](https://sonsoles.me/cograph/reference/shapes.md)
  [`unregister_svg_shape()`](https://sonsoles.me/cograph/reference/shapes.md)
  : Node Shapes
- [`ggplot_robustness()`](https://sonsoles.me/cograph/reference/ggplot_robustness.md)
  : Compare Network Robustness (ggplot2)
- [`is_tna_network()`](https://sonsoles.me/cograph/reference/is_tna_network.md)
  : Check if Network is TNA-based
- [`membership()`](https://sonsoles.me/cograph/reference/membership.md)
  : Get Community Membership
- [`mcml()`](https://sonsoles.me/cograph/reference/mcml.md) : Deprecated
  Alias for csum
- [`n_communities()`](https://sonsoles.me/cograph/reference/n_communities.md)
  : Get Number of Communities
- [`robustness()`](https://sonsoles.me/cograph/reference/robustness.md)
  : Network Robustness Analysis
- [`robustness_auc()`](https://sonsoles.me/cograph/reference/robustness_auc.md)
  : Calculate Area Under Robustness Curve (AUC)
- [`robustness_summary()`](https://sonsoles.me/cograph/reference/robustness_summary.md)
  : Summary of Robustness Analysis
- [`supra_adjacency()`](https://sonsoles.me/cograph/reference/supra_adjacency.md)
  [`supra()`](https://sonsoles.me/cograph/reference/supra_adjacency.md)
  : Supra-Adjacency Matrix
- [`supra_interlayer()`](https://sonsoles.me/cograph/reference/supra_interlayer.md)
  [`extract_interlayer()`](https://sonsoles.me/cograph/reference/supra_interlayer.md)
  : Extract Inter-Layer Block
- [`supra_layer()`](https://sonsoles.me/cograph/reference/supra_layer.md)
  [`extract_layer()`](https://sonsoles.me/cograph/reference/supra_layer.md)
  : Extract Layer from Supra-Adjacency Matrix
- [`verify_with_igraph()`](https://sonsoles.me/cograph/reference/verify_with_igraph.md)
  [`verify_igraph()`](https://sonsoles.me/cograph/reference/verify_with_igraph.md)
  : Verify Against igraph
- [`layer_degree_correlation()`](https://sonsoles.me/cograph/reference/layer_degree_correlation.md)
  [`ldegcor()`](https://sonsoles.me/cograph/reference/layer_degree_correlation.md)
  : Degree Correlation Between Layers
- [`layer_similarity()`](https://sonsoles.me/cograph/reference/layer_similarity.md)
  [`lsim()`](https://sonsoles.me/cograph/reference/layer_similarity.md)
  : Layer Similarity
- [`layer_similarity_matrix()`](https://sonsoles.me/cograph/reference/layer_similarity_matrix.md)
  [`lsim_matrix()`](https://sonsoles.me/cograph/reference/layer_similarity_matrix.md)
  : Pairwise Layer Similarities
- [`splot.net_bootstrap()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.tna_communities()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.cograph_communities()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.net_mlvar()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.netobject()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.boot_glasso()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.wtna_mixed()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot.net_permutation()`](https://sonsoles.me/cograph/reference/splot.md)
  [`splot()`](https://sonsoles.me/cograph/reference/splot.md) : Base R
  Graphics Network Plotting
- [`abbrev_label()`](https://sonsoles.me/cograph/reference/abbrev_label.md)
  [`label_abbrev()`](https://sonsoles.me/cograph/reference/abbrev_label.md)
  : Abbreviate Labels
- [`add_edges()`](https://sonsoles.me/cograph/reference/add_edges.md) :
  Add Edges to a Network
- [`add_nodes()`](https://sonsoles.me/cograph/reference/add_nodes.md) :
  Add Nodes to a Network
- [`as.data.frame(`*`<cograph_motif_analysis>`*`)`](https://sonsoles.me/cograph/reference/as.data.frame.cograph_motif_analysis.md)
  : Tidy table of a motif extraction
- [`as_mcml()`](https://sonsoles.me/cograph/reference/as_mcml.md) :
  Convert to mcml
- [`as_tna()`](https://sonsoles.me/cograph/reference/as_tna.md) :
  Convert cluster_summary to tna Objects
- [`assortativity()`](https://sonsoles.me/cograph/reference/assortativity.md)
  : Degree Assortativity Coefficient
- [`assortativity_attribute()`](https://sonsoles.me/cograph/reference/assortativity_attribute.md)
  [`homophily()`](https://sonsoles.me/cograph/reference/assortativity_attribute.md)
  : Attribute Assortativity (Homophily)
- [`binarize()`](https://sonsoles.me/cograph/reference/binarize.md) :
  Binarize Edge Weights
- [`bind_networks()`](https://sonsoles.me/cograph/reference/bind_networks.md)
  : Combine Two Networks
- [`centralization()`](https://sonsoles.me/cograph/reference/centralization.md)
  : Centralization index
- [`cluster_significance()`](https://sonsoles.me/cograph/reference/cluster_significance.md)
  [`csig()`](https://sonsoles.me/cograph/reference/cluster_significance.md)
  : Test Significance of Community Structure
- [`cograph()`](https://sonsoles.me/cograph/reference/cograph.md) :
  Create a Network Visualization
- [`complement_network()`](https://sonsoles.me/cograph/reference/complement_network.md)
  : Complement of a Network
- [`contract_nodes()`](https://sonsoles.me/cograph/reference/contract_nodes.md)
  : Contract Nodes into Groups
- [`core_periphery()`](https://sonsoles.me/cograph/reference/core_periphery.md)
  : Detect Core-Periphery Structure
- [`disparity_filter()`](https://sonsoles.me/cograph/reference/disparity_filter.md)
  : Disparity Filter
- [`dispersion()`](https://sonsoles.me/cograph/reference/dispersion.md)
  : Dispersion (Backstrom-Kleinberg 2014)
- [`dyad_census()`](https://sonsoles.me/cograph/reference/dyad_census.md)
  : Dyad Census
- [`edge_reciprocity()`](https://sonsoles.me/cograph/reference/edge_reciprocity.md)
  : Edge Reciprocity
- [`ego_networks()`](https://sonsoles.me/cograph/reference/ego_networks.md)
  : Ego-Network Metrics
- [`estrada_index()`](https://sonsoles.me/cograph/reference/estrada_index.md)
  : Estrada Index
- [`extract_motifs()`](https://sonsoles.me/cograph/reference/extract_motifs.md)
  : Extract Motifs from Network Data
- [`extract_triads()`](https://sonsoles.me/cograph/reference/extract_triads.md)
  : Extract Triads with Node Labels
- [`fit_degree_distribution()`](https://sonsoles.me/cograph/reference/fit_degree_distribution.md)
  : Fit Statistical Distributions to Degree Sequence
- [`from_qgraph()`](https://sonsoles.me/cograph/reference/from_qgraph.md)
  : Convert a qgraph object to cograph parameters
- [`from_tna()`](https://sonsoles.me/cograph/reference/from_tna.md) :
  Convert a tna object to cograph parameters
- [`group_centrality()`](https://sonsoles.me/cograph/reference/group_centrality.md)
  : Group Centrality (Everett-Borgatti 1999)
- [`coding`](https://sonsoles.me/cograph/reference/hai_datasets.md)
  [`coding_detailed`](https://sonsoles.me/cograph/reference/hai_datasets.md)
  [`ai_coding`](https://sonsoles.me/cograph/reference/hai_datasets.md)
  [`ai_detailed`](https://sonsoles.me/cograph/reference/hai_datasets.md)
  [`human_ai`](https://sonsoles.me/cograph/reference/hai_datasets.md)
  [`human_ai_detailed`](https://sonsoles.me/cograph/reference/hai_datasets.md)
  : Human-AI Interaction Coding Sequences
- [`invert_weights()`](https://sonsoles.me/cograph/reference/invert_weights.md)
  : Invert Edge Weights (Similarity to Distance and Back)
- [`is_bipartite()`](https://sonsoles.me/cograph/reference/is_bipartite.md)
  : Check if a Matrix Could Be Bipartite
- [`k_shortest_paths()`](https://sonsoles.me/cograph/reference/k_shortest_paths.md)
  : Find K Shortest Loopless Paths (Yen's Algorithm)
- [`layout_circle()`](https://sonsoles.me/cograph/reference/layout_circle.md)
  : Circular Layout
- [`layout_gephi_fr()`](https://sonsoles.me/cograph/reference/layout_gephi_fr.md)
  : Gephi Fruchterman-Reingold Layout
- [`layout_groups()`](https://sonsoles.me/cograph/reference/layout_groups.md)
  : Group-based Layout
- [`layout_oval()`](https://sonsoles.me/cograph/reference/layout_oval.md)
  : Oval Layout
- [`register_layout()`](https://sonsoles.me/cograph/reference/layout_registry.md)
  [`get_layout()`](https://sonsoles.me/cograph/reference/layout_registry.md)
  [`list_layouts()`](https://sonsoles.me/cograph/reference/layout_registry.md)
  : Layout Registry
- [`layout_saqr()`](https://sonsoles.me/cograph/reference/layout_saqr.md)
  : Saqr Layout (Start/End transition flow)
- [`layout_spring()`](https://sonsoles.me/cograph/reference/layout_spring.md)
  : Fruchterman-Reingold Spring Layout
- [`layout_target()`](https://sonsoles.me/cograph/reference/layout_target.md)
  : Target Layout (focal-node, topological)
- [`list_centralities()`](https://sonsoles.me/cograph/reference/list_centralities.md)
  : Catalogue of the Centrality Measures
- [`motif_census()`](https://sonsoles.me/cograph/reference/motif_census.md)
  : Network Motif Analysis
- [`motifs()`](https://sonsoles.me/cograph/reference/motifs.md)
  [`as.data.frame(`*`<cograph_motif_result>`*`)`](https://sonsoles.me/cograph/reference/motifs.md)
  : Network Motif Analysis
- [`mutate_edges()`](https://sonsoles.me/cograph/reference/mutate_edges.md)
  : Add or Change Edge Attributes
- [`mutate_nodes()`](https://sonsoles.me/cograph/reference/mutate_nodes.md)
  : Add or Change Node Attributes
- [`neighborhood_overlap()`](https://sonsoles.me/cograph/reference/neighborhood_overlap.md)
  : Neighborhood Overlap (Jaccard) for Each Edge
- [`normalize_weights()`](https://sonsoles.me/cograph/reference/normalize_weights.md)
  : Normalize Edge Weights
- [`overlay_communities()`](https://sonsoles.me/cograph/reference/overlay_communities.md)
  : Overlay Community Blobs on a Network Plot
- [`list_palettes()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_rainbow()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_colorblind()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_pastel()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_viridis()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_blues()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_reds()`](https://sonsoles.me/cograph/reference/palettes.md)
  [`palette_diverging()`](https://sonsoles.me/cograph/reference/palettes.md)
  : Color Palettes
- [`panel_layout()`](https://sonsoles.me/cograph/reference/panel_layout.md)
  : Configure a custom multi-panel layout
- [`print(`*`<cograph_motif_result>`*`)`](https://sonsoles.me/cograph/reference/print-motifs.md)
  [`print(`*`<cograph_motif_analysis>`*`)`](https://sonsoles.me/cograph/reference/print-motifs.md)
  [`print(`*`<cograph_motifs>`*`)`](https://sonsoles.me/cograph/reference/print-motifs.md)
  : Print motif results
- [`project_bipartite()`](https://sonsoles.me/cograph/reference/project_bipartite.md)
  : Project Bipartite Network to One-Mode
- [`reaching_global()`](https://sonsoles.me/cograph/reference/reaching_global.md)
  : Global Reaching Centrality (Mones, Vicsek & Vicsek 2012)
- [`regulation_net`](https://sonsoles.me/cograph/reference/regulation_net.md)
  : Learning Regulation Transition Network
- [`remove_edges()`](https://sonsoles.me/cograph/reference/remove_edges.md)
  : Remove Edges from a Network
- [`remove_isolates()`](https://sonsoles.me/cograph/reference/remove_isolates.md)
  : Remove Isolated Nodes
- [`remove_nodes()`](https://sonsoles.me/cograph/reference/remove_nodes.md)
  : Remove Nodes from a Network
- [`rename_nodes()`](https://sonsoles.me/cograph/reference/rename_nodes.md)
  : Rename Nodes
- [`render-ggplot`](https://sonsoles.me/cograph/reference/render-ggplot.md)
  : ggplot2 Conversion
- [`render-grid`](https://sonsoles.me/cograph/reference/render-grid.md)
  : Grid Rendering
- [`reorder_nodes()`](https://sonsoles.me/cograph/reference/reorder_nodes.md)
  : Reorder the Nodes of a Network
- [`reverse_edges()`](https://sonsoles.me/cograph/reference/reverse_edges.md)
  : Reverse Edge Direction
- [`rich_club()`](https://sonsoles.me/cograph/reference/rich_club.md) :
  Rich Club Coefficient
- [`rich_club_local()`](https://sonsoles.me/cograph/reference/rich_club_local.md)
  : Local Rich Club Score
- [`shortest_paths()`](https://sonsoles.me/cograph/reference/shortest_paths.md)
  : Compute Shortest Path Distances
- [`simmelian_strength()`](https://sonsoles.me/cograph/reference/simmelian_strength.md)
  : Simmelian Strength (Triangle Count per Edge)
- [`simplify()`](https://sonsoles.me/cograph/reference/simplify.md) :
  Simplify a Network
- [`sn_edges()`](https://sonsoles.me/cograph/reference/sn_edges.md) :
  Set Edge Aesthetics
- [`sn_ggplot()`](https://sonsoles.me/cograph/reference/sn_ggplot.md) :
  Convert Network to ggplot2
- [`sn_layout()`](https://sonsoles.me/cograph/reference/sn_layout.md) :
  Apply Layout to Network
- [`sn_nodes()`](https://sonsoles.me/cograph/reference/sn_nodes.md) :
  Set Node Aesthetics
- [`sn_palette()`](https://sonsoles.me/cograph/reference/sn_palette.md)
  : Apply Color Palette to Network
- [`sn_save()`](https://sonsoles.me/cograph/reference/sn_save.md) : Save
  Network Visualization
- [`sn_save_ggplot()`](https://sonsoles.me/cograph/reference/sn_save_ggplot.md)
  : Save as ggplot2
- [`sn_theme()`](https://sonsoles.me/cograph/reference/sn_theme.md) :
  Apply Theme to Network
- [`soplot()`](https://sonsoles.me/cograph/reference/soplot.md)
  [`sn_render()`](https://sonsoles.me/cograph/reference/soplot.md) :
  Plot Cograph Network
- [`spanning_tree()`](https://sonsoles.me/cograph/reference/spanning_tree.md)
  : Minimum or Maximum Spanning Tree
- [`split_components()`](https://sonsoles.me/cograph/reference/split_components.md)
  : Split a Network into Its Connected Components
- [`student_interactions`](https://sonsoles.me/cograph/reference/student_interactions.md)
  : Student Interaction Edge List
- [`subgraphs()`](https://sonsoles.me/cograph/reference/subgraphs.md) :
  Extract Specific Motif Instances (Subgraphs)
- [`summarize_network()`](https://sonsoles.me/cograph/reference/summarize_network.md)
  [`cnet()`](https://sonsoles.me/cograph/reference/summarize_network.md)
  : Summarize Network by Clusters
- [`symmetrize()`](https://sonsoles.me/cograph/reference/symmetrize.md)
  : Symmetrize a Directed Network
- [`register_theme()`](https://sonsoles.me/cograph/reference/themes.md)
  [`get_theme()`](https://sonsoles.me/cograph/reference/themes.md)
  [`list_themes()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_classic()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_colorblind()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_gray()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_dark()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_minimal()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_viridis()`](https://sonsoles.me/cograph/reference/themes.md)
  [`theme_cograph_nature()`](https://sonsoles.me/cograph/reference/themes.md)
  : Themes
- [`threshold_edges()`](https://sonsoles.me/cograph/reference/threshold_edges.md)
  : Threshold Edges by Weight, Count, Proportion or Density
- [`triad_census()`](https://sonsoles.me/cograph/reference/triad_census.md)
  : Triad Census
- [`trophic_incoherence()`](https://sonsoles.me/cograph/reference/trophic_incoherence.md)
  : Trophic Incoherence Parameter
- [`vulnerability()`](https://sonsoles.me/cograph/reference/vulnerability.md)
  : Node Vulnerability
