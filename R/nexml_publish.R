#' Publish nexml files to the web (defunct)
#'
#' These functions published nexml files to figshare through the `rfigshare`
#' package. That package has been archived on CRAN, so both functions are
#' defunct and now always raise an error. To publish a nexml file, write it with
#' [nexml_write()] and upload it to a data repository directly.
#' @param ... ignored
#' @return None. These functions always raise an error.
#' @name nexml_publish-defunct
#' @aliases nexml_publish nexml_figshare
#' @keywords internal
NULL

#' @rdname nexml_publish-defunct
#' @export
nexml_publish <- function(...){
  .Defunct("nexml_write", msg = publish_defunct_msg("nexml_publish"))
}

#' @rdname nexml_publish-defunct
#' @export
nexml_figshare <- function(...){
  .Defunct("nexml_write", msg = publish_defunct_msg("nexml_figshare"))
}

publish_defunct_msg <- function(fn){
  paste0("'", fn, "()' is defunct because the 'rfigshare' package has been ",
         "archived on CRAN.\nUse 'nexml_write()' to write the file, then ",
         "upload it to a data repository.")
}
