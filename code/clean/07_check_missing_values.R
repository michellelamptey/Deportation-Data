# check that there are no outstanding missing vals
# DOUBLE CHECK that this isn't recoding something real (e.g. "None" for "no conviction").
imap_dfr(select(stays,where(is.character)), function(x, field) {
  matches <- unique(x)
  values <- matches[str_detect(matches,regex("^(unknown|missing|none|n/?a|0|-)$",ignore_case=TRUE)) & !is.na(matches)]
  tibble(name=field,value=values,n=map_int(values,~sum(x==.x,na.rm=TRUE)))
})





# weird values set to NA: age outside 0-100, negative bond amounts, book-out before book-in.
stays <- stays |> mutate(
  age_at_stay_book_in_approximate = if_else(
    between(age_at_stay_book_in_approximate, 0, 100),
    age_at_stay_book_in_approximate, NA),

  across(any_of(c("initial_bond_set_amount", "bond_posted_amount")),
         \(x) if_else(x < 0, NA, x)),

  stay_book_out_date_time = if_else(
    stay_book_out_date_time < stay_book_in_date_time,
    NA, stay_book_out_date_time))

stints <- stints |> mutate(
  age_at_stay_book_in_approximate = if_else(
    between(age_at_stay_book_in_approximate, 0, 100),
    age_at_stay_book_in_approximate, NA),

  across(any_of(c("initial_bond_set_amount", "bond_posted_amount")),
         \(x) if_else(x < 0, NA, x)),

  stay_book_out_date_time = if_else(
    stay_book_out_date_time < stay_book_in_date_time,
    NA, stay_book_out_date_time))
