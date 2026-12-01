#' Semi-circle fan layout for the three-panel comparison pipeline
#'
#' Internal layout helper for the [run_three_panel_comparison()] pipeline.
#' Lays out the two coi-hub nodes (`"<coi>F"`/`"<coi>M"`) on a horizontal
#' axis, with their shared neighbors on a vertical center line and each
#' hub's unshared neighbors fanned into a semicircle on that hub's side
#' (strongest-weighted neighbors placed toward the center of the fan).
#'
#' @param g An igraph object with hub vertices named `"<coi>F"`/`"<coi>M"`
#'   and a `weight` edge attribute.
#' @param coi Cell type of interest (hub prefix).
#' @param spacing Vertical spacing multiplier for shared nodes.
#' @param center_x X-coordinate of the layout's vertical center line.
#' @param offset_x Horizontal offset of each hub from `center_x`.
#' @param radius Fan/center-line radius.
#' @param fan_angle Angular spread (radians) of each hub's semicircle fan.
#'
#' @return A two-column layout matrix with rownames matching vertex names.
#' @noRd
custom_layout_semi_circle <- function(g,
                                       coi,
                                       spacing = 1,
                                       center_x = 0,
                                       offset_x = 3,
                                       radius = 6,
                                       fan_angle = pi) {

  arrange_by_weight <- function(nodes, weights) {
    if (length(nodes) <= 1) {
      return(nodes)
    }

    if (length(nodes) == 2) {
      return(nodes[order(weights, decreasing = TRUE)])
    }

    sorted_indices <- order(weights, decreasing = TRUE)
    sorted_nodes <- nodes[sorted_indices]

    n <- length(sorted_nodes)
    result <- rep(NA, n)

    if (n == 3) {
      result[2] <- sorted_nodes[1]
      result[1] <- sorted_nodes[2]
      result[3] <- sorted_nodes[3]
    } else {
      center <- ceiling(n / 2)
      positions <- integer(n)
      if (n %% 2 == 1) {
        positions[1] <- center
        for (i in 2:n) {
          if (i %% 2 == 0) {
            positions[i] <- center + (i %/% 2)
          } else {
            positions[i] <- center - (i %/% 2)
          }
        }
      } else {
        positions[1] <- center
        positions[2] <- center + 1
        for (i in 3:n) {
          if (i %% 2 == 1) {
            positions[i] <- center - ((i - 1) %/% 2)
          } else {
            positions[i] <- center + 1 + ((i - 2) %/% 2)
          }
        }
      }

      positions <- pmax(1, pmin(n, positions))

      for (i in 1:n) {
        result[positions[i]] <- sorted_nodes[i]
      }

      na_positions <- which(is.na(result))
      if (length(na_positions) > 0) {
        remaining_nodes <- setdiff(sorted_nodes, result[!is.na(result)])
        result[na_positions] <- remaining_nodes[1:length(na_positions)]
      }
    }

    result
  }

  if (any(igraph::V(g)$name == "" | is.na(igraph::V(g)$name) | igraph::V(g)$name == "NA")) {
    idx <- which(igraph::V(g)$name == "" | is.na(igraph::V(g)$name) | igraph::V(g)$name == "NA")
    igraph::V(g)$name[idx] <- paste0("unnamed_", seq_along(idx))
  }

  v_names <- igraph::V(g)$name
  l <- matrix(NA, nrow = igraph::vcount(g), ncol = 2)
  rownames(l) <- v_names

  left_hub <- paste0(coi, "F")
  right_hub <- paste0(coi, "M")

  if (igraph::is_directed(g)) {
    neighbors_left <- if (left_hub %in% igraph::V(g)$name) {
      igraph::union(
        igraph::V(g)[igraph::neighbors(g, left_hub, mode = "in")]$name,
        igraph::V(g)[igraph::neighbors(g, left_hub, mode = "out")]$name
      )
    } else character(0)

    neighbors_right <- if (right_hub %in% igraph::V(g)$name) {
      igraph::union(
        igraph::V(g)[igraph::neighbors(g, right_hub, mode = "in")]$name,
        igraph::V(g)[igraph::neighbors(g, right_hub, mode = "out")]$name
      )
    } else character(0)

  } else {
    neighbors_left <- igraph::V(g)[igraph::neighbors(g, left_hub)]$name
    neighbors_right <- igraph::V(g)[igraph::neighbors(g, right_hub)]$name
  }

  shared_nodes <- intersect(neighbors_left, neighbors_right)

  only_left <- setdiff(neighbors_left, c(shared_nodes, right_hub))
  only_left <- intersect(only_left, v_names)

  only_right <- setdiff(neighbors_right, c(shared_nodes, left_hub))
  only_right <- intersect(only_right, v_names)

  # Shared nodes: vertical center line, ordered by combined weight from both
  # hubs so the strongest connections sit nearest y = 0.
  if (length(shared_nodes) > 0) {
    shared_weights <- sapply(shared_nodes, function(node) {
      left_weight <- 0
      left_edge1 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(left_hub, node))
        if (length(ids) > 0 && ids[1] != 0) igraph::E(g)$weight[ids[1]] else 0
      }, error = function(e) 0)
      left_edge2 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(node, left_hub))
        if (length(ids) > 0 && ids[1] != 0) igraph::E(g)$weight[ids[1]] else 0
      }, error = function(e) 0)
      left_weight <- left_edge1 + left_edge2

      right_weight <- 0
      right_edge1 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(right_hub, node))
        if (length(ids) > 0 && ids[1] != 0) igraph::E(g)$weight[ids[1]] else 0
      }, error = function(e) 0)
      right_edge2 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(node, right_hub))
        if (length(ids) > 0 && ids[1] != 0) igraph::E(g)$weight[ids[1]] else 0
      }, error = function(e) 0)
      right_weight <- right_edge1 + right_edge2

      left_weight + right_weight
    })

    shared_nodes_sorted <- arrange_by_weight(shared_nodes, shared_weights)
    shared_y <- seq(-radius, radius, length.out = length(shared_nodes_sorted)) * (spacing)
    l[match(shared_nodes_sorted, v_names), ] <- cbind(center_x, shared_y)
  } else {
    shared_y <- seq(-radius, radius, length.out = length(shared_nodes)) * (spacing)
    l[match(shared_nodes, v_names), ] <- cbind(center_x, shared_y)
  }

  if (left_hub %in% v_names) {
    l[match(left_hub, v_names), ] <- c(center_x - offset_x, 0)
  }
  if (right_hub %in% v_names) {
    l[match(right_hub, v_names), ] <- c(center_x + offset_x, 0)
  }

  semicircle_coords <- function(n, x_center, y_center = 0, radius, fan_angle = pi, direction = "left") {
    if (n == 1) {
      if (direction == "left") {
        return(matrix(c(x_center - radius, y_center), nrow = 1))
      } else {
        return(matrix(c(x_center + radius, y_center), nrow = 1))
      }
    }

    theta <- seq(-fan_angle / 2, fan_angle / 2, length.out = n)

    if (direction == "left") {
      x <- x_center - radius * cos(theta)
      y <- (y_center + radius) * sin(theta)
    } else if (direction == "right") {
      x <- x_center + radius * cos(theta)
      y <- (y_center + radius) * sin(theta)
    }

    cbind(x, y)
  }

  if (length(only_left) > 0) {
    left_weights <- sapply(only_left, function(node) {
      edge_id1 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(left_hub, node))
        if (length(ids) > 0 && ids[1] != 0) ids[1] else 0
      }, error = function(e) 0)
      edge_id2 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(node, left_hub))
        if (length(ids) > 0 && ids[1] != 0) ids[1] else 0
      }, error = function(e) 0)

      weight <- 0
      if (edge_id1 != 0) {
        weight <- igraph::E(g)$weight[edge_id1]
      } else if (edge_id2 != 0) {
        weight <- igraph::E(g)$weight[edge_id2]
      }
      weight
    })

    only_left_sorted <- arrange_by_weight(only_left, left_weights)

    coords_left <- semicircle_coords(
      length(only_left_sorted),
      x_center = center_x - offset_x,
      radius = radius,
      fan_angle = fan_angle,
      direction = "left"
    )
    l[match(only_left_sorted, v_names), ] <- coords_left

    hub_y_left <- mean(range(coords_left[, 2]))
    if (left_hub %in% v_names) {
      l[match(left_hub, v_names), ] <- c(center_x - offset_x, hub_y_left)
    }
  }

  if (length(only_right) > 0) {
    right_weights <- sapply(only_right, function(node) {
      edge_id1 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(right_hub, node))
        if (length(ids) > 0 && ids[1] != 0) ids[1] else 0
      }, error = function(e) 0)
      edge_id2 <- tryCatch({
        ids <- igraph::get_edge_ids(g, c(node, right_hub))
        if (length(ids) > 0 && ids[1] != 0) ids[1] else 0
      }, error = function(e) 0)

      weight <- 0
      if (edge_id1 != 0) {
        weight <- igraph::E(g)$weight[edge_id1]
      } else if (edge_id2 != 0) {
        weight <- igraph::E(g)$weight[edge_id2]
      }
      weight
    })

    only_right_sorted <- arrange_by_weight(only_right, right_weights)

    coords_right <- semicircle_coords(
      length(only_right_sorted),
      x_center = center_x + offset_x,
      radius = radius,
      fan_angle = fan_angle,
      direction = "right"
    )
    l[match(only_right_sorted, v_names), ] <- coords_right

    hub_y_right <- mean(range(coords_right[, 2]))
    if (right_hub %in% v_names) {
      l[match(right_hub, v_names), ] <- c(center_x + offset_x, hub_y_right)
    }
  }

  na_rows <- which(apply(l, 1, function(x) any(is.na(x))))
  if (length(na_rows) > 0) {
    warning("Unplaced nodes: ", paste(rownames(l)[na_rows], collapse = ", "))
    l[na_rows, ] <- 0
  }

  l
}
