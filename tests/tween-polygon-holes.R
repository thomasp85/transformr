library(transformr)

outer <- rbind(c(0, 0), c(8, 0), c(8, 8), c(0, 8), c(0, 0))
long_hole <- rbind(c(2, 2), c(2, 5), c(5, 5), c(5, 2), c(3, 2), c(2, 2))
short_hole <- rbind(c(3, 2), c(3, 4), c(6, 4), c(6, 2), c(3, 2))

from <- data.frame(geo = sf::st_sfc(sf::st_polygon(list(outer, long_hole))))
to <- data.frame(geo = sf::st_sfc(sf::st_polygon(list(outer, short_hole))))
forward <- tween_sf(from, to, 'linear', 5)
reverse <- tween_sf(to, from, 'linear', 5)
stopifnot(identical(as.integer(forward$.frame), 1:5))
stopifnot(identical(as.integer(reverse$.frame), 1:5))
stopifnot(identical(forward$geo[[1]], from$geo[[1]]))
stopifnot(identical(forward$geo[[5]], to$geo[[1]]))
ring_count <- function(geometry) length(unique(sf::st_coordinates(geometry)[, 'L1']))
stopifnot(all(vapply(c(forward$geo, reverse$geo), ring_count, integer(1)) == 2L))
stopifnot(all(sf::st_is_valid(forward$geo)), all(sf::st_is_valid(reverse$geo)))

as_vertices <- function(hole) {
  coords <- rbind(outer, c(NA_real_, NA_real_), hole)
  data.frame(x = coords[, 1], y = coords[, 2])
}
forward_vertices <- tween_polygon(
  as_vertices(long_hole), as_vertices(short_hole), 'linear', 5
)
reverse_vertices <- tween_polygon(
  as_vertices(short_hole), as_vertices(long_hole), 'linear', 5
)
stopifnot(identical(as.integer(unique(forward_vertices$.frame)), 1:5))
stopifnot(identical(as.integer(unique(reverse_vertices$.frame)), 1:5))
stopifnot(identical(as.integer(forward_vertices$.frame[is.na(forward_vertices$x)]), 1:5))
stopifnot(identical(as.integer(reverse_vertices$.frame[is.na(reverse_vertices$x)]), 1:5))
