#' Internal functions used by functions from the `isimip_client` package for
#' Python (https://github.com/ISI-MIP/isimip-client) developed by the Potsdam
#' Institute for Climate Impact Research and made available under a MIT license.
#' R translation of the `isimip_client` package was done with the assistance
#' of Claude (model Opus 5.5).
#'
#' @noRd
#'


# Define default APIs to be used in the isimip_client session. APIs can be
# updated using: `options(isimip.files_api_url = "api_url_here")`.
.isimip_files_api_url <- function(){
  getOption("isimip.files_api_url", "https://files.isimip.org/api/v2")
}
.isimip_data_api_url <- function(){
  getOption("isimip.data_api_url", "https://data.isimip.org/api/v1")
}


# Perform a request and return the JSON body in human-readable form. When HTTP
# errors are returned, the function stops with the server's error message (e.g.,
# {"status": "error", "errors": {...}}). If a job fails validation, then a HTTP
# 400 error is returned.
.isimip_perform <- function(req){
  resp <- req |>
    req_user_agent("fishmipR") |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()

  body <- tryCatch(resp_body_json(resp), error = function(e) NULL)

  if(resp_is_error(resp)){
    details <- if(!is.null(body)){
      jsonlite::toJSON(body, auto_unbox = TRUE, pretty = TRUE)
    }else{
      resp_body_string(resp)
    }
    stop(sprintf("ISIMIP API request failed (HTTP %s):\n%s",
                 resp_status(resp),
                 details),
         call. = FALSE)
  }
  if(is.null(body)){
    stop("ISIMIP API returned a response that is not valid JSON.",
         call. = FALSE)
  }
  body
}


# This function logs the status of a request. If the request is finished, it
# also returns the file URL.
.isimip_log_job <- function(job){
  if(identical(job$status, "finished")){
    message(sprintf("job %s %s file_url=%s", job$id, job$status, job$file_url))
  }else{
    message(sprintf("job %s %s", job$id, job$status))
  }
}


# Equivalent of FilesApiMixin.post_job() in Python.
# Arguments:
# data:    list with paths and operations to be requested from the API and
#          converted to JSON. The API expects multipart/form-data where the job
#          description is sent as a *file* part named "data" containing JSON
# uploads: (optional) character vector of local files to be included in request
#          (e.g., gridded masks, shapefiles)
# poll:    (optional) seconds between status checks. If set to NULL, request
#          result returns immediately
# APIs can be updated using: `options(isimip.files_api_url = "api_url_here")`.
.isimip_post_job <- function(data,
                             uploads = NULL,
                             poll = NULL){
  req <- request(.isimip_files_api_url())

  if(is.null(uploads)){
    req <- req_body_json(req, data, auto_unbox = TRUE)
  }else{
    # every upload is a file part named after its file name
    uploads <- path.expand(uploads)

    missing <- uploads[!file.exists(uploads)]
    if(length(missing) > 0){
      stop("Upload file(s) not found: ",
           paste(missing, collapse = ", "),
           call. = FALSE)
    }

    data_file <- tempfile(fileext = ".json")
    on.exit(unlink(data_file), add = TRUE)
    writeLines(jsonlite::toJSON(data, auto_unbox = TRUE, digits = NA),
               data_file)

    parts <- list(data = curl::form_file(data_file,
                                         type = "application/json",
                                         name = "data"))
    for(u in uploads){
      parts[[basename(u)]] <- curl::form_file(u, name = basename(u))
    }
    req <- req_body_multipart(req, !!!parts)
  }

  message("submitting job: ",
          jsonlite::toJSON(data, auto_unbox = TRUE, digits = NA))
  job <- .isimip_perform(req)
  .isimip_log_job(job)

  if(!is.null(poll)){
    job <- isimip_get_job_status(job$job_url, poll = poll)
  }
  job
}


# Turn a single path or a vector of paths into a JSON array.
.as_paths <- function(paths){
  as.list(as.character(paths))
}


# Checking bounding box limits are within expected value range
.check_bbox <- function(bbox_lims){
  if(!is.numeric(bbox_lims) || length(bbox_lims) != 4 ||
     !setequal(names(bbox_lims), c("xmin", "xmax", "ymin", "ymax"))){
    stop("bbox_lims must be a named numeric vector of length four with names:
         'xmin', 'xmax', 'ymin', and 'ymax'.", call. = FALSE)
  }
  stopifnot(
    bbox_lims[["xmin"]] >= -180, bbox_lims[["xmin"]] <= 180,
    bbox_lims[["xmax"]] >= -180, bbox_lims[["xmax"]] <= 180,
    bbox_lims[["ymin"]] >= -90, bbox_lims[["ymin"]] <= 90,
    bbox_lims[["ymax"]] >= -90, bbox_lims[["ymax"]] <= 90
  )
  list(bbox_lims[["xmin"]], bbox_lims[["xmax"]],
       bbox_lims[["ymin"]], bbox_lims[["ymax"]])
}


# Checking latitude and longitude coordinates are within expected value range
.check_point <- function(lat_lon){
  if(!is.numeric(lat_lon) || length(lat_lon) != 2 ||
     !setequal(names(lat_lon), c("lat", "lon"))){
    stop("lat_lon must be a named numeric vector of length two with names:
         'lat' and 'lon'.", call. = FALSE)
  }
  stopifnot(lat_lon[["lat"]] >= -90, lat_lon[["lat"]] <= 90,
            lat_lon[["lon"]] >= -180, lat_lon[["lon"]] <= 180)
  list(lat_lon[["lat"]], lat_lon[["lon"]])
}


# Finding file paths in ISIMIP repository, which are needed to submit a request.
# Equivalent to client.files(...) / client.datasets(...) in Python.
# API can be updated using: `options(isimip.data_api_url = "api_url_here")`.
.isimip_list <- function(endpoint,
                         ...,
                         max_results = 1000){
  req <- request(paste0(.isimip_data_api_url(), endpoint)) |>
    req_url_query(...)
  response <- .isimip_perform(req)
  results <- response$results
  while(length(results) < max_results && !is.null(response[["next"]])){
    response <- .isimip_perform(request(response[["next"]]))
    results <- c(results, response$results)
  }
  results
}
