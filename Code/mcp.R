# Computes a minimum convex polygon (MCP) from a set of spatial points.
# Points beyond the given distance percentile from the centroid are excluded
# before the convex hull is calculated, which removes outlier fixes that would
# otherwise inflate the home range estimate.
mcp <- function(x, percentile = 95) {
  centroid <- sf::st_centroid(sf::st_union(x))
  dist     <- as.numeric(sf::st_distance(x, centroid))
  x_filter <- x[dist <= quantile(dist, percentile / 100), ]
  sf::st_convex_hull(sf::st_union(x_filter))
}
