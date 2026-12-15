short_book_ins <- stays_model |> filter(in_short_window) |> pull(stay_book_in_date_time)
split_date <- quantile(short_book_ins, 1 - test_share, type = 1)
val_date   <- quantile(short_book_ins[short_book_ins <= split_date], 1 - validation_share, type = 1)
c(validation_from = format(val_date), test_from = format(split_date))

train <- stays_model |> filter(stay_book_in_date_time <= val_date)
valid <- stays_model |> filter(stay_book_in_date_time >  val_date, stay_book_in_date_time <= split_date)
test  <- stays_model |> filter(stay_book_in_date_time >  split_date)

write_csv(tibble(split=c("train","valid","test"),rows=c(nrow(train),nrow(valid),nrow(test)),
    positives=c(sum(train$circular_transfer),sum(valid$circular_transfer),sum(test$circular_transfer))),
    file.path("outputs/full",paste0("split_",window,".csv")))
rm(stays_model)
invisible(gc())
c(train = mean(train$circular_transfer), valid = mean(valid$circular_transfer), test = mean(test$circular_transfer))
# note: some training outcomes are only observed after the validation/test periods start
# (the follow-up window runs past the split date); mention in the write-up
