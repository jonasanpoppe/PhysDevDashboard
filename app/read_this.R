# A figure's footer (Milestone 1.4: Readability): one sentence that stays visible (what
# the figure shows), the rest folded under "How to read this", closed by
# default. The same component on every page.
#
#   read_this(shown, ...)   the footer's content: `shown`, then each further
#                           argument a paragraph in the fold (NULLs dropped)
#   read_footer(shown, ...) the card's footer with that content
#   read_footer_output(id)  the card's footer for a server-built one
#                           (renderUI(read_this(...)) in the module)

read_this <- function(shown, ...) {
  more <- Filter(Negate(is.null), list(...))
  tagList(
    div(class = "read-shown", shown),
    if (length(more)) tags$details(
      class = "read-this",
      tags$summary("How to read this"),
      lapply(more, \(p) tags$p(class = "mb-1", p)))
  )
}

read_footer <- function(shown, ...) card_footer(class = "small text-muted", read_this(shown, ...))

read_footer_output <- function(id) card_footer(class = "small text-muted", uiOutput(id))
