#' Submitters: who entered fieldwork in each year (names and emails, private)
#'
#' Sourced by data_prep.R

# PEOPLE =======================================================================

ip_groups <- load_xl("wav_all_ip_groups.xlsx")
ip <- load_xl("wav_all_ip.xlsx")

submitter_list <- baseline_final |>
  distinct(year, fsn, group_seq_no) |>
  left_join(ip_groups, relationship = "many-to-many") |>
  drop_na(interested_party_seq_no) |>
  summarize(
    n_fieldwork = n(),
    fieldwork_ids = paste(unique(fsn), collapse = ", "),
    .by = c(year, interested_party_seq_no, last_name, first_name, primary_email)
  ) |>
  arrange(desc(year), last_name, first_name)

submitter_list |> write_csv("submitter_list.csv", na = "")

# group_descs <- ip_groups |>
#   summarize(
#     group_desc = paste(unique(str_to_title(paste(first_name, last_name))), collapse = ", "),
#     .by = group_seq_no
#   )
