#' Load the water mask used for predation indices (water = 1, land = NA)
#' Read it once per session and pass it to predation_kernels() / predation_index().
#' @export
load_water_mask = function(path = "//storage-ua.slu.se/research$/Aqua/Områdesskydd och havsplanering/GIS-filer/baltic_sea_bathymetry_database/BSBD_0.9.6_250m/BSBD_0.9.6_250m.tif"){
  land = terra::rast(path)
  land = terra::crop(land, terra::ext(4.25e+06, 5.45e+06, 3.3e+06, 5e+06))
  land = terra::ifel(land < 0, 1, NA)
  land
}


# helper: x/y of the nearest water cell (in the CRS of land) within radius, NA if none
nearest_water = function(land, xy, radius){
  out = matrix(NA_real_, nrow(xy), 2, dimnames = list(NULL, c("x", "y")))
  cells = terra::cellFromXY(land, xy)
  inwater = !is.na(cells)
  inwater[inwater] = !is.na(terra::extract(land, cells[inwater])[, 1])
  out[inwater, ] = terra::xyFromCell(land, cells[inwater])
  for(i in which(!inwater)){
    e = terra::ext(xy[i, 1] - radius, xy[i, 1] + radius, xy[i, 2] - radius, xy[i, 2] + radius)
    if(is.null(terra::intersect(e, terra::ext(land)))) next
    w = terra::crds(terra::crop(land, e), na.rm = TRUE)
    if(nrow(w) == 0) next
    d = sqrt((w[, 1] - xy[i, 1])^2 + (w[, 2] - xy[i, 2])^2)
    if(min(d) <= radius) out[i, ] = w[which.min(d), ]
  }
  out
}


# helper: project lat/long data frame to x/y in the CRS of land
project_xy = function(df, land){
  v = terra::vect(as.data.frame(df[, c("long", "lat")]), geom = c("long", "lat"), crs = "EPSG:4326")
  terra::crds(terra::project(v, terra::crs(land)))
}


#' Normalised distance kernels for colonies/haul-outs
#'
#' The slow part of predation_index(). For every unique colony/haul-out (lat/long in dataframe.counts)
#' it computes the kernel once (independent of year and count), scaled so it sums to 1 over all
#' water cells, and stores its value (per m2) at every unique location in dataframe.extract.
#' Returns a matrix: rows = sites, columns = extraction locations.
#' @export
predation_kernels = function(dataframe.counts, dataframe.extract, species, land = load_water_mask(),
                             search_radius = 10000, verbose = TRUE){

  if(!(species %in% c("cormorant", "grey_seal"))) stop("Species has to be 'cormorant' or 'grey_seal'.")
  max_dist = if(species == "cormorant") 30000 else 60000
  sigma = max_dist / 2.576 # 99% of a 1D normal within max_dist (in 2D only ~96%; truncated and renormalised anyway)
  cell_area = prod(terra::res(land)) # 250*250 m2

  # unique sites and extraction locations
  sites = unique(as.data.frame(dataframe.counts)[, c("long", "lat")])
  pts = unique(as.data.frame(dataframe.extract)[, c("long", "lat")])
  site_key = paste(sites$long, sites$lat)
  pt_key = paste(pts$long, pts$lat)

  # values are read at the nearest water cell (same as extract(..., search_radius) on the total map)
  pt_xy = nearest_water(land, project_xy(pts, land), search_radius)

  # seals travel by water: move haul-outs on land to the nearest water cell
  site_xy = project_xy(sites, land)
  if(species == "grey_seal") site_xy = nearest_water(land, site_xy, search_radius)

  K = matrix(0, nrow(sites), nrow(pts), dimnames = list(site_key, pt_key))
  K[, is.na(pt_xy[, 1])] = NA # extraction points with no water within search_radius

  # only sites that can reach an extraction point (water distance >= straight-line distance)
  ok_pt = which(!is.na(pt_xy[, 1]))
  reach = sapply(seq_len(nrow(sites)), function(i){
    if(is.na(site_xy[i, 1]) || length(ok_pt) == 0) return(FALSE)
    any(sqrt((pt_xy[ok_pt, 1] - site_xy[i, 1])^2 + (pt_xy[ok_pt, 2] - site_xy[i, 2])^2) <= max_dist + 500)
  })
  if(species == "grey_seal") K[is.na(site_xy[, 1]), ] = NA # haul-out with no water within search_radius

  todo = which(reach)
  for(j in seq_along(todo)){
    i = todo[j]
    if(verbose && (j %% 10 == 0 || j == length(todo))) message("Site ", j, " of ", length(todo))

    # a path of <= max_dist never leaves this box, so cropping does not change the result
    d = max_dist + 1000
    r = terra::crop(land, terra::ext(site_xy[i, 1] - d, site_xy[i, 1] + d, site_xy[i, 2] - d, site_xy[i, 2] + d))

    if(species == "cormorant"){ # straight line, may fly over land
      dists = terra::distance(r, terra::vect(site_xy[i, , drop = FALSE], crs = terra::crs(land)), rasterize = TRUE)
    }
    if(species == "grey_seal"){ # by water only
      tgt = r
      tgt[terra::cellFromXY(r, site_xy[i, , drop = FALSE])] = 2
      dists = terra::costDist(tgt, target = 2)
    }

    k = exp(-dists^2 / (2 * sigma^2))               # = dnorm(d, 0, sigma) / dnorm(0, 0, sigma)
    k = terra::ifel(dists > max_dist, 0, k)          # zero beyond max distance
    k = terra::mask(k, r)                            # land = NA
    k = k / terra::global(k, "sum", na.rm = TRUE)[1, 1] / cell_area # sums to 1 individual; per m2

    inbox = ok_pt[pt_xy[ok_pt, 1] > terra::xmin(r) & pt_xy[ok_pt, 1] < terra::xmax(r) &
                    pt_xy[ok_pt, 2] > terra::ymin(r) & pt_xy[ok_pt, 2] < terra::ymax(r)]
    if(length(inbox) == 0) next
    v = terra::extract(k, pt_xy[inbox, , drop = FALSE])[, 1]
    v[is.na(v)] = 0 # water cells the seal cannot reach
    K[i, inbox] = v
  }

  K
}


#' Calculating seal or cormorant predation index
#'
#' Count data has to contain the columns lat, long, year and count. The dataset for which to extract
#' values has to contain the columns lat, long and year. Species has to be 'cormorant' or 'grey_seal'.
#' Pass `kernels` from predation_kernels() to skip the slow part when calling the function many times
#' with the same sites and locations (e.g. different counts per area).
#' @export
#' @examples
#' land = load_water_mask()
#' dataframe.extract = data.frame(year = 2023, long = 16.68711, lat = 57.50516)
#' dataframe.counts = subset(load_cormorant_census_counts(), year == 2023)
#' predation = predation_index(dataframe.counts, dataframe.extract, "cormorant", land = land)
predation_index = function(dataframe.counts, dataframe.extract, species, land = NULL, kernels = NULL,
                           search_radius = 10000, verbose = TRUE){

  if(!all(c("long", "lat", "year", "count") %in% names(dataframe.counts))) stop("Count data has to contain the columns lat, long, year and count.")
  if(!all(c("long", "lat", "year") %in% names(dataframe.extract))) stop("The dataset for which to extract values has to contain the columns lat, long and year.")
  if(!(species %in% c("cormorant", "grey_seal"))) stop("Species has to be 'cormorant' or 'grey_seal'.")
  years = sort(unique(dataframe.extract$year))
  if(!all(years %in% dataframe.counts$year)) stop("You do not have count data for these years: ",
                                                  paste(setdiff(years, dataframe.counts$year), collapse = ", "))

  if(is.null(kernels)){
    if(is.null(land)) land = load_water_mask()
    kernels = predation_kernels(dataframe.counts, dataframe.extract, species, land, search_radius, verbose)
  }

  site_key = paste(dataframe.counts$long, dataframe.counts$lat)
  pt_key = paste(dataframe.extract$long, dataframe.extract$lat)
  if(!all(site_key %in% rownames(kernels)) || !all(pt_key %in% colnames(kernels)))
    stop("kernels do not cover all sites/locations: run predation_kernels() on all of them.")

  # predation = sum over sites of count * kernel, per year
  dataframe.extract$predation = NA_real_
  for(y in years){
    cy = dataframe.counts$year == y
    ey = dataframe.extract$year == y
    dataframe.extract$predation[ey] =
      as.vector(as.numeric(dataframe.counts$count[cy]) %*% kernels[site_key[cy], pt_key[ey], drop = FALSE])
  }

  dataframe.extract
}
