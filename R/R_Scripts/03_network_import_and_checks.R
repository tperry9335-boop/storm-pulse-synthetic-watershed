
# ============================================================
# PHASE 3 — IMPORT AND CHECK THE SYNTHETIC NETWORK
# ============================================================

# The network was prepared in ArcGIS Pro and exported as a GeoPackage.
# R is used here to inspect and route the network.

library(sf)
library(igraph)


# ---- Import the synthetic stream network ----

reaches <- st_read(
  "data/synthetic_network.gpkg",
  layer = "synthetic_reaches",
  quiet = TRUE
)


# ---- Inspect the imported network ----

names(reaches)
glimpse(reaches)
st_crs(reaches)
unique(st_geometry_type(reaches))


# ---- Check network geometry and attributes ----

network_summary <- reaches %>%
  summarise(
    number_of_reaches = n(),
    unique_reach_ids = n_distinct(reach_id),
    minimum_length_m = min(length_m, na.rm = TRUE),
    maximum_length_m = max(length_m, na.rm = TRUE),
    minimum_strahler_order =
      min(strahler_order, na.rm = TRUE),
    maximum_strahler_order =
      max(strahler_order, na.rm = TRUE),
    missing_reach_id =
      sum(is.na(reach_id)),
    missing_from_node =
      sum(is.na(from_node)),
    missing_to_node =
      sum(is.na(to_node)),
    missing_length_m =
      sum(is.na(length_m)),
    invalid_geometries =
      sum(!st_is_valid(reaches))
  )

network_summary


# ---- Confirm reach IDs are unique ----

reach_id_check <- reaches %>%
  summarise(
    number_of_reaches = n(),
    unique_reach_ids = n_distinct(reach_id),
    duplicate_reach_ids =
      n() - n_distinct(reach_id)
  )

reach_id_check


# ---- Remove geometry for network calculations ----

reach_attributes <- reaches %>%
  st_drop_geometry()


# ============================================================
# PHASE 5 — CONSTRUCT THE DIRECTED NETWORK
# ============================================================


# from_node is the upstream node.
# to_node is the downstream node.

edges <- reach_attributes %>%
  transmute(
    from = as.character(from_node),
    to = as.character(to_node)
  )


# Create a directed graph from upstream to downstream.

network_graph <- graph_from_data_frame(
  edges,
  directed = TRUE
)


# Confirm that the network has no directed cycles.

network_is_dag <- is_dag(network_graph)

network_is_dag


# ---- Identify headwater and outlet nodes ----

from_nodes <- unique(
  as.character(reach_attributes$from_node)
)

to_nodes <- unique(
  as.character(reach_attributes$to_node)
)

headwater_nodes <- setdiff(
  from_nodes,
  to_nodes
)

outlet_nodes <- setdiff(
  to_nodes,
  from_nodes
)

length(headwater_nodes)
length(outlet_nodes)


# ---- Identify headwater reaches ----

headwater_reaches <- reach_attributes %>%
  filter(
    as.character(from_node) %in% headwater_nodes
  ) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

headwater_reaches


# ---- Identify outlet reaches ----

outlet_reaches <- reach_attributes %>%
  filter(
    as.character(to_node) %in% outlet_nodes
  ) %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

outlet_reaches

