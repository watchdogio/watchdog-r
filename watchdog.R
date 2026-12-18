watchdog_payload <- function(site, name, path, props = NULL) {
  size <- function(s) nchar(enc2utf8(s), type = "bytes")
  scalar <- function(s) is.character(s) && length(s) == 1L && !is.na(s)
  stopifnot(scalar(site), scalar(name), scalar(path))
  stopifnot(nzchar(trimws(site)), nzchar(trimws(name)), size(name) <= 80,
            startsWith(path, "/"), size(path) <= 1024, !grepl("[?#]", path),
            !grepl("[[:cntrl:]]", paste0(name, path)))
  event <- list(name = name, path = path)
  if (!is.null(props)) {
    stopifnot(is.list(props), length(props) > 0, !is.null(names(props)),
              all(nzchar(names(props))), !anyDuplicated(names(props)),
              size(jsonlite::toJSON(props, auto_unbox = TRUE)) <= 2048)
    event$props <- props
  }
  body <- jsonlite::toJSON(list(site = site, events = list(event)), auto_unbox = TRUE)
  stopifnot(size(body) <= 32768)
  charToRaw(enc2utf8(body))
}

watchdog_send <- function(endpoint, site, name, path, props = NULL) {
  stopifnot(length(endpoint) == 1L, grepl("^https://[^/[:space:]]+", endpoint),
            !grepl("[?#@[:cntrl:]]", endpoint))
  body <- watchdog_payload(site, name, path, props)
  handle <- curl::new_handle(postfields = body, followlocation = FALSE, timeout = 10,
                             useragent = "WatchdogR/1")
  curl::handle_setheaders(handle, "Content-Type" = "text/plain;charset=UTF-8")
  curl::curl_fetch_memory(endpoint, handle = handle)$status_code
}
