#' Get the member states of polymorphic and uncertain states
#'
#' Lists which states make up each polymorphic or uncertain state defined in
#' a nexml object. [get_characters()] returns only the symbol of such a state,
#' for example `"1 and 0"`, which does not reliably identify its members.
#'
#' @param nex a nexml object
#' @return a data.frame with one row for each member of each polymorphic or
#'  uncertain state set, and no rows if none are defined. The columns are
#'  - `characters`, `states`: the ids of the characters block and the states
#'    block in which the state set is defined
#'  - `state`: the id of the polymorphic or uncertain state set
#'  - `symbol`, `label`: the symbol and label of the state set
#'  - `state.type`: either `"polymorphic"` or `"uncertain"`
#'  - `member`: the id of the member state
#'  - `member_symbol`, `member_label`: the symbol and label of the member state
#'  - `member_type`: `"standard"`, or `"uncertain"` or `"polymorphic"` if the
#'    member is itself a state set
#'
#'  Symbols and labels are of type character, and are `NA` if not available.
#' @details NeXML allows an uncertain state set to be a member of a polymorphic
#'  state set. Such members are returned as they are, and not expanded. Their
#'  own members are given in the rows with the respective value of `state`.
#'
#'  Symbols of molecular states (such as `"A"` for DNA) are currently not
#'  retained when a NeXML file is read, so `member_symbol` is `NA` for these.
#'  Use the id in `member` instead.
#'
#'  States are defined independently of characters, and several characters can
#'  use the same states. To find the characters, join by the ids of the states
#'  block, see examples.
#' @seealso [get_characters()] with `include_state_types = TRUE` for finding
#'  which cells of the character matrix are polymorphic or uncertain.
#' @importFrom dplyr bind_rows left_join
#' @export
#' @examples
#' f <- system.file("examples", "ontotrace-result.xml", package="RNeXML")
#' nex <- read.nexml(f)
#' members <- get_state_members(nex)
#' members[, c("symbol", "state.type", "member_symbol", "member_label")]
#'
#' # which characters use these states?
#' chars <- get_level(nex, "characters/format/char")
#' merge(chars[, c("characters", "states", "char", "label")],
#'       members[, c("characters", "states", "state", "member")],
#'       by = c("characters", "states"))
get_state_members <- function(nex) {
  ids <- c("characters", "states", "state")
  path <- "characters/format/states/"

  ## All definitions of one kind of state, with uniform columns
  definitions <- function(element, type) {
    df <- as.data.frame(get_level(nex, paste0(path, element)))
    column <- function(name) {
      if (is.null(df[[name]])) rep(NA_character_, nrow(df))
      else as.character(df[[name]])
    }
    data.frame(characters = column("characters"), states = column("states"),
               state = column(element), symbol = column("symbol"),
               label = column("label"), state.type = rep(type, nrow(df)),
               stringsAsFactors = FALSE)
  }

  ## References from state sets of one kind to their members
  references <- function(element) {
    df <- get_level(nex, paste0(path, element, "/member"))
    if (nrow(df) == 0) return(NULL)
    data.frame(characters = df$characters, states = df$states,
               state = df[[element]], member = df$state,
               stringsAsFactors = FALSE)
  }

  sets <- dplyr::bind_rows(definitions("polymorphic_state_set", "polymorphic"),
                           definitions("uncertain_state_set", "uncertain"))
  members <- dplyr::bind_rows(
    data.frame(characters = character(), states = character(),
               state = character(), member = character(),
               stringsAsFactors = FALSE),
    references("polymorphic_state_set"),
    references("uncertain_state_set"))
  ## files written by RNeXML before 2.4.12 can list a member twice
  members <- unique(members)

  targets <- dplyr::bind_rows(definitions("state", "standard"), sets)
  names(targets) <- c("characters", "states", "member",
                      "member_symbol", "member_label", "member_type")

  out <- dplyr::left_join(members, sets, by = ids)
  out <- dplyr::left_join(out, targets,
                          by = c("characters", "states", "member"))
  out <- out[, c(ids, "symbol", "label", "state.type",
                 "member", "member_symbol", "member_label", "member_type")]
  rownames(out) <- NULL
  out
}
