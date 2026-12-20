# Secondary sources (#145, lit-15). APA 7 (section 8.6) cites a work known
# only through another "as cited in" the work that was read, and lists only
# that work. These helpers let the tests of the help pages and the articles
# hold them to that.

# Each "as cited in" citation in `text`, as the work cited and the source it
# was read in, both written "Surname (year)".
nomo_test_secondary_citations <- function(text) {
  found <- regmatches(text, gregexpr(
    "[A-Z][[:alpha:]-]+('s)? [(][0-9]{4}, [^()]*as cited in [^()]+[)]", text
  ))[[1L]]
  data.frame(
    work = sub("^([A-Z][[:alpha:]-]+)('s)? [(]([0-9]{4}).*$", "\\1 (\\3)", found),
    source = sub("^.*as cited in ([A-Z][[:alpha:]-]+)[^()]*([0-9]{4})[)]$", "\\1 (\\2)", found)
  )
}


# Every in-text citation of `work`, "Surname (year)", in `text`, whether or
# not it is an "as cited in" one: "Surname (year", "Surname's (year", or
# "Surname, year".
nomo_test_count_citations <- function(work, text) {
  surname <- sub(" [(].*$", "", work)
  year <- sub("^.*[(]([0-9]{4})[)]$", "\\1", work)
  pattern <- paste0("\\b", surname, "('s)?,? [(]?", year, "\\b")
  lengths(regmatches(text, gregexpr(pattern, text)))
}


# Whether a reference list holds `work`, "Surname (year)": an entry that
# begins with the surname and gives the year after the authors.
nomo_test_listed <- function(work, references) {
  surname <- sub(" [(].*$", "", work)
  year <- sub("^.*[(]([0-9]{4})[)]$", "\\1", work)
  grepl(paste0("\\b", surname, ", [^()]*[(]", year, "[)]"), references)
}
