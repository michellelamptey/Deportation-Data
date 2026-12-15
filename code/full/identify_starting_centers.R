# Check whether transport codes drive the starting-facility result. Only
# admissions whose actual first code is outside HOLD/HUB are eligible.
source("code/full/initialize_analysis.R")
z <- readRDS("data/full/paths.rds")
s <- readRDS("data/full/stint_keys.rds") |>
  transmute(id=match(stay_ID,z$stay),code=detention_facility_code,at=book_in_date_time) |>
  arrange(id,at)
stopifnot(all(!is.na(s$id)))
# Omitting a HOLD/HUB-only detour cannot create a return to the first center.
hub <- str_detect(z$origin,"HOLD|HUB")
centers <- s |> filter(!hub[id],!str_detect(code,"HOLD|HUB")) |>
  filter(!coalesce(id==lag(id) & code==lag(code),FALSE)) |>
  filter(duplicated(id),code==z$origin[id])
index <- match(seq_len(nrow(z)),centers$id)
back_center <- centers$at[index]
stopifnot(all(is.na(back_center) | (!hub & !is.na(z$back_at) & back_center>=z$back_at)))
saveRDS(tibble(stay=z$stay,eligible=!hub,back_center),"data/full/center_paths.rds",compress=FALSE)
audit <- z |> mutate(center=back_center,transport=hub) |>
  summarise(stays=n(), observed_returns=sum(!is.na(back_at)),
    after_multiple_stops=sum(return_visit>3,na.rm=TRUE),
    after_151_days=sum(back_at>begin+days(151),na.rm=TRUE),
    center_returns=sum(!is.na(center)),.by=c(partition,transport,exact))
write_csv(audit,"outputs/full/starting_codes.csv")
# A new admission following verified discharge is a separate event. Count
# whether the first observed code appears again without calling it a transfer.
first <- z |> arrange(begin,stay) |> filter(!duplicated(person)) |>
  select(person,first_stay=stay,first_code=origin,begin,end,exact,verified_exit,back_at)
m <- match(z$person,first$person)
later <- z$stay!=first$first_stay[m] & first$verified_exit[m] & z$begin>first$end[m]
later_hit <- s |> filter(later[id],code==first$first_code[m[id]]) |> pull(id)
people <- first |>
  mutate(again=seq_len(n()) %in% m[later_hit],another_stay=seq_len(n()) %in% m[which(later)]) |>
  summarise(first_observed_people=n(),later_after_verified_exit=sum(another_stay),
    revisited_on_later_stay=sum(again),during_first_stay=sum(!is.na(back_at)),
    either_period=sum(again|!is.na(back_at)),.by=exact)
print(people,width=Inf)
write_csv(people,"outputs/full/later_stays.csv")
print(audit |> summarise(across(where(is.numeric),sum)),width=Inf)
