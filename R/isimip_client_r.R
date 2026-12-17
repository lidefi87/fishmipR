#Klar, J. ISIMIP client [Computer software]. https://doi.org/10.5281/zenodo.18460227
# Incluir info sobre isimip-client en las funciones de R traducidas.
# Otra opcion: @source \url{https://doi.org/10.5281/zenodo.18460227}

# incluir datos en RDA o RDS similar a mtcars usando usethis
# taller forwards tiene info de como incluir datos que no tenga formato
# nativo en R


#' Get the status of a request submitted to ISIMIP API
#' @description This function checks the status of a request submitted to the
#' ISIMIP API once, or multiple times at intervals set by the user until the
#' request is completed. Once the request is complete, it also retrieves the
#' URL of the queried ISIMIP file. This function is a translation of the
#' `get_job` function from the `isimip_client` package in Python.
#' @param job_url the `job_url` element of a job returned by isimip_* functions.
#' @param poll (optional) number of seconds between status checks until API
#' request is completed. If set to NULL, it checks once and returns status
#' immediately after the status check is completed.
#' @source `get_job` function from the `isimip_client` package in Python:
#'  \url{https://doi.org/10.5281/zenodo.18460227}
#'
#' @return List containing `id`, `job_url`, `status` ("queued", "started",
#' "finished",  "failed"), `meta`, and once request is completed the `file_name`
#' and `file_url`.
isimip_get_job_status <- function(job_url,
                                  poll = NULL){
  repeat{
    job <- .isimip_perform(request(job_url))
    .isimip_log_job(job)
    if(is.null(poll) || !(job$status %in% c("queued", "started"))){
      return(job)
    }
    Sys.sleep(poll)
  }
}


#' Submit an ISIMIP API request with specific set of operations.
#'
#' @param paths character vector representing ISIMIP file paths (e.g.,
#' "ISIMIP3a/InputData/climate/ocean/gfdl-mom6-cobalt2/file_name.nc"). For more
#' information about file naming structure, please refer to the ISIMIP
#' repository: \url{https://data.isimip.org/}.
#' @param operations list of operations to be included in API request. The list
#' must be a named list, e.g.
#' list(list(operation = "cutout_bbox", bbox = list(5.8, 10.6, 45.8, 47.9))).
#' @param uploads (optional) character vector containing local files needed to
#' perform operations to be requested from ISIMIP API (e.g., masks or
#' shapefiles containing limits of the area of interest).
#' @param poll (optional) number of seconds between status checks until API
#' request is completed. If set to NULL, it checks once and returns status
#' immediately after the status check is completed.
#'
#' @source `isimip_client` package for Python:
#' \url{https://doi.org/10.5281/zenodo.18460227}
isimip_submit_job <- function(paths,
                              operations,
                              uploads = NULL,
                              poll = NULL){
  .isimip_post_job(list(paths = .as_paths(paths), operations = operations),
                   uploads = uploads,
                   poll = poll)
}


# Spatial subsetting operations -------------------------------------------------
# Differences between the operations (as in the ISIMIP "Configure download" page):
#   select_*  -> time series for the region/point (mean over area if mean = TRUE),
#                optionally as CSV
#   mask_*    -> keeps the global grid, sets everything outside the region to NA
#   cutout_*  -> crops the grid to the region (smaller files)
#
# bbox order is west, east, south, north (degrees). point order is lat, lon.

#' Select ISIMIP data using a bounding box.
#'
#' @description Select ISIMIP data using a bounding box defined by the user.
#'
#' @param paths character vector representing ISIMIP file paths (e.g.,
#' `ISIMIP3a/InputData/climate/ocean/gfdl-mom6-cobalt2/file_name.nc`). For more
#' information about file naming structure, please refer to the ISIMIP
#' repository: \url{https://data.isimip.org/}.
#' @param bbox_lims named numeric vector of length four (4), with `xmin`,
#' `xmax`, `ymin`, and `ymax` representing the bounding box limits in decimal
#' degrees. For example: c(xmin = -1, xmax = 16.6, ymax = 48.6, ymin = 47.9).
#' @param mean a boolean (logical) value. Default is FALSE, which returns
#' files of interest (provided in `paths`) cropped to the bounding box (provided
#' in `bbox_lims`). If set to TRUE, the function computes the mean values for
#' each time step using all grid cells within the bounding box (provided in
#' `bbox_lims`). Mean values are calculated for all files of interest (provided
#' in `paths`).
#' @param csv a boolean (logical) value. Default is FALSE, which returns results
#' of the API request as a SpatRaster object. If set to TRUE, this function
#' returns the results as a csv file instead.
#' @param poll (optional) number of seconds between status checks until API
#' request is completed. If set to NULL, it checks once and returns status
#' immediately after the status check is completed.
#'
#' @return A list containing the `file_name`, `file_url` (URL where requested
#' file can be downloaded from), `id`, `job_url` (URL where request status can
#' be checked), `meta` (request metadata), `status`, `ttl` (time to live, which
#' refers to the time in seconds before the requested file is deleted from the
#' ISIMIP server). This list can then be used to download the requested file
#' using the `isimip_download()` function.
#'
#' @source `isimip_client` package for Python:
#' \url{https://doi.org/10.5281/zenodo.18460227}
#'
# examplesIf requireNamespace("httr2") && requireNamespace("curl") && requireNamespace("jsonlite")
# tambien examples

# # example code
# path <- paste0(
# "ISIMIP3b/OutputData/marine-fishery_global/DBPM/ipsl-cm6a-lr/future/",
# "dbpm_ipsl-cm6a-lr_nobasd_picontrol_nat_default_bd30cm_global_monthly_2015_2100.nc")
# mean_vals <- isimip_select_bbox(path,
# c(xmin = -70, xmax = 0, ymin = -80, ymax = -60),
# mean = TRUE,
# csv = TRUE,
# poll = 20)
# mean_vals
# curl::curl_download(mean_vals$file_url, file.path("../", test_isi$file_name))
isimip_select_bbox <- function(paths,
                               bbox_lims,
                               mean = FALSE,
                               csv = FALSE,
                               poll = NULL){
  isimip_submit_job(paths,
                    list(list(operation = "select_bbox",
                              bbox = .check_bbox(bbox_lims),
                              compute_mean = mean,
                              output_csv = csv)),
                    poll = poll)
}


#' Select the grid cell containing a point.
#'
#' @description Select ISIMIP data using a single grid cell defined by the user.
#'
#' @param paths character vector representing ISIMIP file paths (e.g.,
#' `ISIMIP3a/InputData/climate/ocean/gfdl-mom6-cobalt2/file_name.nc`). For more
#' information about file naming structure, please refer to the ISIMIP
#' repository: \url{https://data.isimip.org/}.
#' @param lat_lon named numeric vector of length two (4), with `lat` and `lon`
#' representing the coordinates in decimal degrees of the point of interest.
#' For example: c(lat = -10, lon = 47.9).
#' @param csv a boolean (logical) value. Default is FALSE, which returns results
#' of the API request as a SpatRaster object. If set to TRUE, this function
#' returns the results as a csv file instead.
#' @param poll (optional) number of seconds between status checks until API
#' request is completed. If set to NULL, it checks once and returns status
#' immediately after the status check is completed.
#'
#' @source `isimip_client` package for Python:
#' \url{https://doi.org/10.5281/zenodo.18460227}
#'
#' @return A list containing the `file_name`, `file_url` (URL where requested
#' file can be downloaded from), `id`, `job_url` (URL where request status can
#' be checked), `meta` (request metadata), `status`, `ttl` (time to live, which
#' refers to the time in seconds before the requested file is deleted from the
#' ISIMIP server). This list can then be used to download the requested file
#' using the `isimip_download()` function.
#'
isimip_select_point <- function(paths,
                                lat_lon,
                                csv = FALSE,
                                poll = NULL){
  isimip_submit_job(paths,
                    list(list(operation = "select_point",
                              point = .check_point(lat_lon),
                              output_csv = csv)),
                    poll = poll)
}



