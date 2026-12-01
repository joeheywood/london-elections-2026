library(DBI)
library(RSQLite)

library(readxl)
library(readr)

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(glue)

source("R/create_gis_data.R")


inner_boros <- data.frame(
  LAD22NM = c("Camden", "Hackney", "Hammersmith & F.", "Haringey", "Islington", 
                 "Kensington & C.", "Lambeth", "Lewisham", "Newham", "Southwark", 
                 "Tower Hamlets",  "Wandsworth", "Westminster"),
  LAD22CD = c("E09000007", "E09000012", "E09000013", "E09000014", "E09000019",
              "E09000020", "E09000022", "E09000023", "E09000025", "E09000028",
              "E09000030", "E09000032", "E09000033")
) 

create_table_1 <- function() {
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  on.exit(dbDisconnect(con), add = TRUE)
  
  elected <- dbGetQuery( con, "SELECT lad22cd, lad22nm, party_code FROM candidates_all WHERE elected == 1" ) |> 
    arrange(LAD22CD)
  
  
  elected <- elected |> 
    summarise(.by = c(LAD22NM, party_code), el = n()) |> 
    pivot_wider(names_from = "party_code", values_from = el, values_fill = 0) |> 
    select(LAD22NM, CON, LAB, LD, GRE, RUK, ASP, REA, IND) 
  
  save(elected, file = "data/elected_table.RData")
}



create_table_2 <- function() {
  
  # Connect to the database.
  #
  # NOTE: As with `save_postal_to_csv()`, `database_path` is currently assumed
  #       to exist outside the function.
  con <- dbConnect(SQLite(), database_path)
  
  # Retrieve all candidate results.
  candidates_all <- dbGetQuery(
    con,
    "SELECT * FROM candidates_all"
  )
  dbDisconnect(con)
  
  # Calculate the mean number of votes for each party in each ward.
  #
  # `n` records how many candidates are represented in the group.
  #
  # `val` is the mean vote count. The use of mean() rather than sum() appears
  # deliberate, but is worth checking depending on what the intended map is
  # meant to represent.
  dat <- candidates_all |>
    summarise(
      .by = c(
        wd22cd,
        ward,
        LAD22NM,
        LAD22CD,
        official_party_name,
        party_code
      ),
      n = n(),
      val = mean(votes, na.rm = TRUE)
    ) |>
    ungroup() |> 
    rename(borough = LAD22NM)
  
  inner <- dat |>
    filter(LAD22CD %in% inner_boros$LAD22CD) %>% 
    summarise(
      .by = c(official_party_name, party_code), 
      val = sum(val, na.rm = TRUE)
    )
  outer <- dat |>
    filter(!LAD22CD %in% inner_boros$LAD22CD) %>% 
    summarise(
      .by = c(official_party_name, party_code), 
      val = sum(val, na.rm = TRUE)
    )
  
  
  codes <- c("LAB", "CON", "LD", "GRE", "REA", "IND", "RUK")
  dat$party_code[which(!dat$party_code %in% codes)] <- "OTH"
  inner$party_code[which(!inner$party_code %in% codes)] <- "OTH"
  outer$party_code[which(!outer$party_code %in% codes)] <- "OTH"
  
  br_dat <- summarise(dat, .by = c(borough), x = sum(val)) 
  
  # dat is returned implicitly.
  share_votes1 <- dat |> 
    summarise(.by = c(borough, party_code), v = sum(val)) |> 
    left_join(br_dat, by = "borough") |> 
    mutate(p = ((v / x)*100))|>
    mutate(p = round(p, 1))|>
    select(borough, party_code, p) |> 
    pivot_wider(names_from = party_code, values_from = p) |> 
    select(borough, CON, LAB, LD, GRE,RUK, REA, IND, OTH) |> 
    arrange(borough)
  
  inner_ttl <- sum(inner$val )
  outer_ttl <- sum(outer$val )
  all_ttl <- sum(dat$val)
  
  inner_row <- inner |>
    summarise(.by = party_code, v = sum(val)) |>
    mutate(p = ((v / inner_ttl)*100), borough = "Inner London")|>
    select(borough, party_code, p) |>
    pivot_wider(names_from = party_code, values_from = p) |> 
    mutate(REA = 0) |> 
    select(borough, CON, LAB, LD, GRE, RUK, REA, IND, OTH)
    
  outer_row <- outer |>
    summarise(.by = party_code, v = sum(val)) |>
    mutate(p = ((v / outer_ttl)*100), borough = "Outer London")|>
    select(borough, party_code, p) |>
    pivot_wider(names_from = party_code, values_from = p) |> 
    select(borough, CON, LAB, LD, GRE, RUK, REA, IND, OTH)
  
  total_row <- dat |>
    summarise(.by = party_code, v = sum(val)) |>
    mutate(p = ((v / all_ttl)*100), borough = "London")|>
    select(borough, party_code, p) |>
    pivot_wider(names_from = party_code, values_from = p) |> 
    select(borough, CON, LAB, LD, GRE, RUK, REA, IND, OTH)
  
  share_votes1 <- bind_rows(share_votes1, inner_row, outer_row, total_row)
    
    
 # INNER... 
  save(share_votes1, file = "data/share_votes_1.RData")
}


add_col_to_table_3 <- function() {
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  
  # Retrieve all candidate results.
  candidates_all <- dbGetQuery(
    con,
    "SELECT * FROM candidates_all"
  )
  
  # if there isn't a matching row in `geo_lkp`.
  election_stats <- dbGetQuery(
    con,
    paste0(
      "SELECT e.wd22cd, entitled_electors, ballots_polling, valid_ballots, num_councillors, turnout, ",
      "ballots_postal, ward, LAD22NM, rb_official_mark, rb_more_candidates, rb_voter_defined, ",
      "rb_unmarked_void, rb_rejected_part, rejected_ballots ",
      "FROM election_stats e ",
      "LEFT JOIN geo_lkp g ON e.wd22cd = g.wd22cd;"
    )
  )
  dbDisconnect(con)
  
  election_stats$entitled_electors_nm <- convert_to_numeric_integer(election_stats$entitled_electors)
  total_electorate <- sum(election_stats$entitled_electors_nm)
  
  election_stats$ballots_polling_nm <- convert_to_numeric_integer(election_stats$ballots_polling)
  election_stats$ballots_postal_nm <- convert_to_numeric_integer(election_stats$ballots_postal)
  election_stats$number_voting <- election_stats$ballots_polling_nm + election_stats$ballots_postal_nm
  num_voting <- sum(election_stats$number_voting)
  
  
  election_stats$lack_mark <- convert_to_numeric_integer(election_stats$rb_official_mark)
  election_stats$more_candidates <- convert_to_numeric_integer(election_stats$rb_more_candidates)
  election_stats$voter_identified <- convert_to_numeric_integer(election_stats$rb_voter_defined)
  election_stats$unmarked <- convert_to_numeric_integer(election_stats$rb_unmarked_void)
  
  turnout <- num_voting / total_electorate
  
  election_stats$total_rejected <- election_stats$lack_mark + election_stats$more_candidates + 
    election_stats$voter_identified + election_stats$unmarked
  
  rejected <- sum(election_stats$total_rejected)
  
  
  valid_ballots <- num_voting - rejected
  
  # ## task for Jamie ##
  # wdf <- election_stats |> 
  #   select(LAD22NM, ward, electors = entitled_electors_nm, polls = ballots_polling_nm, postal = ballots_postal_nm, total_voting = number_voting)
  # bdf <- wdf |> 
  #   summarise(.by = "LAD22NM", electors = sum(electors), 
  #             total_voting = sum(total_voting), 
  #             polls = sum(polls), 
  #             postal = sum(postal)) |> 
  #   arrange(LAD22NM)
  # 
  # write_csv(wdf, "output/electors_summary.csv")
  # write_csv(bdf, "output/electors_summary_borough.csv")
  
  
  
  nm_cnd <- nrow(candidates_all)
  nm_sts <- sum(candidates_all$elected)
  cnd_p_st <- nm_cnd / nm_sts
  elct <- total_electorate
  nm_vt <- num_voting
  tnt <- (nm_vt / elct)*100
  
  poll <- sum(election_stats$ballots_polling_nm)
  post <- sum(election_stats$ballots_postal_nm)
  
  l_mrk <- sum(election_stats$lack_mark)
  mr_cnd <- sum(election_stats$more_candidates)
  vtr_id <- sum(election_stats$voter_identified)
  unmkd <- sum(election_stats$unmarked)
  rej <- l_mrk + mr_cnd + vtr_id + unmkd
  vb <- nm_vt - rej
  
  summ <- tribble(
    ~stat,                                     ~`2026`, ~`2022`, ~`2018`, ~`2014`, ~`2010`,
    "Total number of candidates",              nm_cnd,  6191,    6554,    6951,    6828,
    "Total number of seats",                   nm_sts,  1817,    1833,    1851,    1861,
    "Total number of seats contested",         nm_sts,  1817,    1833,    1851,    1861,
    "Average number of candidates per seat",   cnd_p_st,3.1,     3.6,     3.8,     3.7,
    "Total electorate",                        elct,    6042390, 5962160, 5878824, 5689223, 
    "Number voting",                           nm_vt,   2146159, 2315166, 2284882, 3524643,
    "Percentage voting",                       tnt,     35.5,    38.8,    38.9,    62.0,
    "Number at polling stations",              poll,    1445312, 1722464, 1754441, 2945839, 
    "Number of postal votes",                  post,    700847,  592702,  530441,  578803,
    "Lacking the official mark",               l_mrk,   192,     82,      201,     64,
    "Voting for more candidates than entitled",mr_cnd,  3154,    2746,    3020,    3874, 
    "Marked so that voter could be identified",vtr_id,  161,     374,     164,     756,
    "Unmarked or wholly void",                 unmkd,   8070,    4978,    9678,    16869,
    "Total rejected in whole",                 rej,     11577,    8158,   13208,   22371, 
    "Total number of valid ballot papers",     vb,      2134582, 2307008, 2271723, 3502273
  )
  save(summ, file = "data/summary_table.RData")
}

add_number_councillors_row <- function() {
  con <- dbConnect(SQLite(), database_path)
  
  # Retrieve all candidate results.
  candidates_all <- dbGetQuery(
    con,
    "SELECT * FROM candidates_all WHERE elected = 1"
  )
  
  
  
  
  dbDisconnect(con)
  
  
  
  con <- length(which(candidates_all$party_code == "CON"))
  lab <- length(which(candidates_all$party_code == "LAB"))
  ld <- length(which(candidates_all$party_code == "LD"))
  oth <- length(which(!candidates_all$party_code %in% c("CON", "LAB", "LD")))
  tot <- con + lab + ld + oth
  
  
  num_councillors <- tribble(
    ~Year,  ~CON, ~LAB, ~LD,  ~Other, ~Total,
    "2026", con,  lab,  ld,   oth,    tot,
    "2022", 404,  1156, 180,  77,     1817,
    "2018", 511,  1123, 154,  45,     1833,
    "2014", 612,  1060, 116,  63,     1851,
    "2010", 717,  875,  246,  23,     1861,
    "2006", 785,  684,  317,  75,     1861,
    "2002", 653,  866,  309,  33,     1861,
    "1998", 538,  1050, 301,  28,     1917,
    "1994", 519,  1044, 323,  31,     1917,
    "1990", 731,  925,  229,  29,     1914,
    "1986", 685,  957,  249,  23,     1914,
    "1982", 980,  781,  124,  29,     1914,
    "1978", 960,  882,  30,   36,     1908,
    "1974", 713,  1090, 27,   37,     1867,
    "1971", 597,  1221, 9,    36,     1863,
    "1968", 1438, 350,  10,   65,     1863,
    "1964", 668,  1112, 13,   66,     1859
  )
  save(num_councillors, file = "data/num_councillors_ts.RData")
  
}



add_percentage_councillors_row <- function() {
  norm <- calculate_to_ward()
  
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  
  election_stats <- dbGetQuery(
    con,
    paste0(
      "SELECT wd22cd, entitled_electors, ballots_polling, ballots_postal ",
      "FROM election_stats;"
    )
  )
  dbDisconnect(con)
  
  election_stats$entitled_electors_nm <- convert_to_numeric_integer(election_stats$entitled_electors)
  total_electorate <- sum(election_stats$entitled_electors_nm)
  
  election_stats$ballots_polling_nm <- convert_to_numeric_integer(election_stats$ballots_polling)
  election_stats$ballots_postal_nm <- convert_to_numeric_integer(election_stats$ballots_postal)
  election_stats$number_voting <- election_stats$ballots_polling_nm + election_stats$ballots_postal_nm
  num_voting <- sum(election_stats$number_voting)
  
  total_votes <- sum(norm$val)
  
  lab_perc <- (sum(norm$val[which(norm$party_code == "LAB")]) / total_votes)*100
  con_perc <- (sum(norm$val[which(norm$party_code == "CON")]) / total_votes)*100
  ld_perc <- (sum(norm$val[which(norm$party_code == "LD")]) / total_votes)*100
  oth_perc <- (sum(norm$val[which(!norm$party_code %in% c("CON", "LAB", "LD"))]) / total_votes)*100
  data.frame(lab_perc, con_perc, ld_perc, oth_perc)
  tnt26 <- (num_voting / total_electorate) * 100
  
  share_vote_time_series <- tribble(
  ~year, ~`% poll`, ~CON, ~LAB, ~LD, ~Other,
  "2026", tnt26, con_perc, lab_perc, ld_perc, oth_perc,
  "2022", 35.5,  26.2,     42.2,     14.1,    17.5,
  "2018", 38.8,  29.0,     44.1,     12.7,    14.2,
  "2014", 38.9,  26.1,     37.4,     10.2,    26.3,
  "2010", 62.0,  32.0,     32.6,     22.0,    13.4,
  "2006", 37.9,  35.1,     27.6,     20.3,    17.0,
  "2002", 31.8,  34.4,     33.8,     20.3,    11.6,
  "1998", 34.7,  32.3,     40.5,     20.6,    6.6,
  "1994", 46.1,  31.3,     41.5,     21.8,    5.4,
  "1990", 48.1,  37.8,     38.3,     14.1,    9.7,
  "1986", 45.4,  35.8,     37.4,     23.8,    3.1,
  "1982", 43.8,  43.0,     30.4,     24.6,    2.0,
  "1978", 42.9,  49.6,     39.6,     6.4,     4.4,
  "1974", 36.3,  41.7,     42.9,     12.3,    3.1,
  "1971", 38.7,  39.4,     53.1,     4.2,     3.3,
  "1968", 35.8,  60.1,     28.3,     7.2,     4.4
  ) 
  save(share_vote_time_series, file = "data/share_vote_time_series.RData")
  
}

number_candidates_votes_table <- function() {
  con <- dbConnect(SQLite(), database_path)
  # Retrieve all candidate results.
  candidates_all <- dbGetQuery(
    con,
    "SELECT * FROM candidates_all"
  )
  dbDisconnect(con)
  candidates_all$inner <- candidates_all$LAD22CD %in% inner_boros$LAD22CD
  
  candidates_all$party_code[which(!candidates_all$party_code %in% c("LAB", "CON", "LD"))] <- "OTH"
  
  votes <- candidates_all |> 
    summarise(.by = c(party_code, LAD22NM, inner), votes = sum(votes)) |> 
    pivot_wider(names_from = party_code, values_from = votes, names_prefix = "v_") |> 
    arrange(LAD22NM)
  
  i_v <- votes |> 
    filter(inner == TRUE) |> 
    summarise(
      v_CON = sum(v_CON, na.rm = TRUE),
      v_LAB = sum(v_LAB, na.rm = TRUE),
      v_LD = sum(v_LD, na.rm = TRUE),
      v_OTH = sum(v_OTH, na.rm = TRUE) ) |> 
    mutate(LAD22NM = "Inner London", inner = TRUE)
  
  o_v <- votes |> 
    filter(inner == FALSE) |> 
    summarise(
      v_CON = sum(v_CON, na.rm = TRUE),
      v_LAB = sum(v_LAB, na.rm = TRUE),
      v_LD = sum(v_LD, na.rm = TRUE),
      v_OTH = sum(v_OTH, na.rm = TRUE) ) |> 
    mutate(LAD22NM = "Outer London", inner = TRUE)
    
  ttl <- votes |> 
    summarise(
      v_CON = sum(v_CON, na.rm = TRUE),
      v_LAB = sum(v_LAB, na.rm = TRUE),
      v_LD = sum(v_LD, na.rm = TRUE),
      v_OTH = sum(v_OTH, na.rm = TRUE) ) |> 
    mutate(LAD22NM = "London", inner = NA)
  
  votes <- bind_rows(votes, i_v, o_v, ttl) |> select(-inner)
  
  
  num_cands <- candidates_all |> 
    summarise(.by = c(party_code, LAD22NM, inner), candidates = n()) |> 
    pivot_wider(names_from = party_code, values_from = candidates, names_prefix = "n_") |> 
    arrange(LAD22NM)
  
  i_c <- num_cands |> 
    filter(inner == TRUE) |> 
    summarise(
      n_CON = sum(n_CON, na.rm = TRUE),
      n_LAB = sum(n_LAB, na.rm = TRUE),
      n_LD = sum(n_LD, na.rm = TRUE),
      n_OTH = sum(n_OTH, na.rm = TRUE) ) |> 
    mutate(LAD22NM = "Inner London", inner = TRUE)
  
  o_c <- num_cands |> 
    filter(inner == FALSE) |> 
    summarise(
      n_CON = sum(n_CON, na.rm = TRUE),
      n_LAB = sum(n_LAB, na.rm = TRUE),
      n_LD = sum(n_LD, na.rm = TRUE),
      n_OTH = sum(n_OTH, na.rm = TRUE) ) |> 
    mutate(LAD22NM = "Outer London", inner = TRUE)
  
  ttlc <- num_cands |> 
    summarise(
      n_CON = sum(n_CON, na.rm = TRUE),
      n_LAB = sum(n_LAB, na.rm = TRUE),
      n_LD = sum(n_LD, na.rm = TRUE),
      n_OTH = sum(n_OTH, na.rm = TRUE) ) |> 
    mutate(LAD22NM = "London", inner = NA)
  
  num_cands <- bind_rows(num_cands, i_c, o_c, ttlc) |> select(-inner)
  
  nm_cands_vts <- left_join(votes, num_cands) |> 
    mutate(total_cands = n_CON + n_LAB + n_LD + n_OTH,
           total_votes = v_CON + v_LAB + v_LD + v_OTH) |> 
    select(Borough = LAD22NM, n_CON, n_LAB, n_LD, n_OTH, n_Total = total_cands, 
           v_CON, v_LAB, v_LD, v_OTH, v_Total = total_votes) 
  save(nm_cands_vts, file = "data/nm_cands_vts.RData")
  
}

num_votes_table <- function() {
  norm <- calculate_to_ward()
  norm$party_code[which(!norm$party_code %in% c("LAB", "CON", "LD", "GRE", "RUK"))] <- "OTH"
  total_votes <- sum(norm$val)
  n_votes <- norm |> 
    summarise(.by = c(LAD22NM, party_code), v = sum(val)) |> 
    pivot_wider(names_from = party_code, values_from = v) |> 
    arrange(LAD22NM) |> 
    select(LAD22NM, CON, LAB, LD, GRE, RUK, OTH)
  save(n_votes, file = "data/num_votes_table.RData")
  n_votes
}


share_votes_table <- function(n_votes) {
  # n_votes$total <- n_votes$CON + n_votes$LAB + n_votes$LD + n_votes$GRE + n_votes$RUK + n_votes$OTH
  # share_votes <- n_votes |> select(LAD22NM, total)
  # share_votes$LAB <- n_votes$LAB / n_votes$total
  # share_votes$CON <- n_votes$CON / n_votes$total
  # share_votes$LD <- n_votes$LD / n_votes$total
  # share_votes$GRE <- n_votes$GRE / n_votes$total
  # share_votes$RUK <- n_votes$RUK / n_votes$total
  # share_votes$OTH <- n_votes$OTH / n_votes$total
  
  norm <- calculate_to_ward()
  norm$party_code[which(!norm$party_code %in% c("LAB", "CON", "LD", "GRE", "RUK"))] <- "OTH"
  sums <- norm |> summarise(.by = LAD22NM, s = sum(val))
  sv <- norm |> 
    summarise(.by = c(party_code, LAD22NM), v = sum(val) ) |> 
    left_join(sums) |> 
    mutate(p = v / s) 
  
  stand <- sv |> 
    select(LAD22NM, party_code, v) |> 
    pivot_wider(names_from = party_code, values_from = v, names_prefix = "v_")
  
  stand_tots <- data.frame(
    LAD22NM = "London",
    v_LAB = sum(stand$v_LAB),
    v_CON = sum(stand$v_CON),
    v_LD = sum(stand$v_LD),
    v_RUK = sum(stand$v_RUK),
    v_GRE = sum(stand$v_GRE),
    v_OTH = sum(stand$v_OTH)
  )
  
  ttl_stnd <- sum(sv$v)
  
  stand <- bind_rows(stand, stand_tots)
  
  prcs <- sv |> 
    select(LAD22NM, party_code, p) |> 
    mutate(p = round(p*100, 1)) |> 
    pivot_wider(names_from = party_code, values_from = p, names_prefix = "p_")
  
  
  prcs_ttl <- data.frame(
    LAD22NM = "London",
    p_LAB = stand_tots$v_LAB / ttl_stnd,
    p_CON = stand_tots$v_CON / ttl_stnd,
    p_RUK = stand_tots$v_RUK / ttl_stnd,
    p_GRE = stand_tots$v_GRE / ttl_stnd,
    p_LD = stand_tots$v_LD / ttl_stnd,
    p_OTH = stand_tots$v_OTH / ttl_stnd
  )
  
  prcs <- bind_rows(prcs, prcs_ttl)
  
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  
  election_stats <- dbGetQuery(
    con,
    paste0(
      "SELECT LAD22NM, entitled_electors, ballots_polling, ballots_postal ",
      "FROM election_stats e ",
      "INNER JOIN geo_lkp g ON e.wd22cd = g.WD22CD;"
    )
  )
  dbDisconnect(con)
  
  election_stats$ee <- convert_to_numeric_integer(election_stats$entitled_electors)
  election_stats$post <- convert_to_numeric_integer(election_stats$ballots_postal)
  election_stats$poll <- convert_to_numeric_integer(election_stats$ballots_polling)
  
  turnout <- election_stats |> 
    mutate(votes = post + poll) |> 
    summarise(.by = LAD22NM, votes = sum(votes), el = sum(ee)) |> 
    mutate(Turnout = round(((votes / el)*100), 1)) |> 
    select(LAD22NM, Turnout)
  
  stand_prc <- stand |> 
    left_join(prcs, by = "LAD22NM") |> 
    left_join(turnout, by = "LAD22NM") |> 
    arrange(LAD22NM) |> 
    select(LAD22NM, 
           v_CON, v_LAB, v_LD, v_GRE, v_RUK, v_OTH,
           p_CON, p_LAB, p_LD, p_GRE, p_RUK, p_OTH,
           Turnout
           )
  
    
  
  save(stand_prc, file = "data/stand_prc.RData")
}

parties_table <- function() {
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  party_data <- dbGetQuery(
    con,  
    paste0("SELECT votes, party, official_party_name, party_code, elected FROM candidates c ",
           "INNER JOIN party_lookup pl ON c.party = pl.ward_party_name") 
    ) 
  dbDisconnect(con)
  head(party_data)
  
  parties_table <- party_data |> 
    summarise(.by = c(party_code, official_party_name), v = sum(votes), n = n(), 
              el = sum(elected)  ) |> 
    mutate(vpc = round(v / n)) |> 
    arrange(desc(v))
  save(parties_table, file = "data/parties_table.RData")
}

get_turnout_table <- function() {
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  
  # Retrieve all c
  
  # if there isn't a matching row in `geo_lkp`.
  election_stats <- dbGetQuery(
    con,
    paste0(
      "SELECT e.wd22cd, ward, LAD22NM, entitled_electors, ballots_polling, turnout, ",
      "ballots_postal ",
      "FROM election_stats e ",
      "LEFT JOIN geo_lkp g ON e.wd22cd = g.wd22cd;"
    )
  )
  dbDisconnect(con)
  
  xx <- str_replace_all(
    election_stats$turnout,
    "\\%",
    ""
  )
  
  # Convert the cleaned values to numeric.
  xy <- as.numeric(xx)
  
  # Standardise values greater than 1.
  #
  # Values such as 45 represent 45%, whereas the desired representation is
  # 0.45. Values already expressed as decimals (e.g. 0.45) are left alone.
  xy[which(xy > 1)] <- xy[which(xy > 1)] / 100
  
  election_stats$adj_turnout <- round((xy*100), 1)
  
  
  
  es <- election_stats |> 
    mutate(ee = convert_to_numeric_integer(entitled_electors),
           poll = convert_to_numeric_integer(ballots_polling),
           pst = convert_to_numeric_integer(ballots_postal),
           ) |> 
    mutate(total_votes = poll + pst) |> 
    mutate(tnt = total_votes / ee) |> 
    mutate(tnt = round(tnt * 100, 1)) |> 
    mutate(diff = abs(tnt - adj_turnout)) |> 
    arrange(desc(tnt))  
  
  high_tnt <- head(es, n = 5)
  low_tnt <- tail(es, n = 5)
  
  boros <- es |> 
    summarise(.by = (LAD22NM), tv = sum(total_votes), ee = sum(ee) ) |> 
    mutate(tnt = tv / ee) |> 
    arrange(desc(tnt))
  boros <- boros[c(1,32),]
  
  tnt_figure <- sum(es$total_votes) / sum(es$ee)
  
  save(high_tnt, low_tnt, boros, tnt_figure, file = "data/turnout_page.RData")
  
  ### Corrections
  # Lewisham, Catford - should be 3779 ballots_polling
  # Croydon, Thornton Heath, turnout should be .357
  # Hillingdon, Yeading, think entitled electors should be 2387
  # Waltham Forest, Valley . think entitled elections should be 2467
  # Waltham Forest, Chingford Green. think entitled elections should be 3817
  # Enfield, Upper Edmonton. think entitled elections should be 3817
  
  con <- dbConnect(SQLite(), "data/elections_2026.sqlite")
  
  dbSendQuery(con, "UPDATE election_stats SET entitled_electors = '12011' WHERE wd22cd = 'E05013717' ") # Catford (turnout doesn't match, out by 40%)
  dbSendQuery(con, "UPDATE election_stats SET ballots_polling = '3779' WHERE wd22cd = 'E05013717' ") # Catford (turnout doesn't match, out by 40%)
  dbSendQuery(con, "UPDATE election_stats SET turnout = '0.357' WHERE wd22cd = 'E05011486' ") # Thornton Heath - looks like a typo
  dbSendQuery(con, "UPDATE election_stats SET entitled_electors = '8500' WHERE wd22cd = 'E05013583' ") # Yeading in Hillingdon (out by .7)
  dbSendQuery(con, "UPDATE election_stats SET ballots_polling = '2387' WHERE wd22cd = 'E05013583' ") # Yeading in Hillingdon (out by .7)
  dbSendQuery(con, "UPDATE election_stats SET entitled_electors = '10088' WHERE wd22cd = 'E05013901' ") # Valley in Waltham Forest
  dbSendQuery(con, "UPDATE election_stats SET ballots_polling = '2467' WHERE wd22cd = 'E05013901' ") # Valley in Waltham Forest
  dbSendQuery(con, "UPDATE election_stats SET entitled_electors = '8688' WHERE wd22cd = 'E05013885' ") # Chingford Green in Waltham Forest
  dbSendQuery(con, "UPDATE election_stats SET ballots_polling = '3817' WHERE wd22cd = 'E05013885' ") # Chingford Green in Waltham Forest
  dbSendQuery(con, "UPDATE election_stats SET entitled_electors = '9939' WHERE wd22cd = 'E05013694' ") # Upper Edmonton in Enfield
  dbSendQuery(con, "UPDATE election_stats SET ballots_polling = '2043' WHERE wd22cd = 'E05013694' ") # Upper Edmonton in Enfield
  dbSendQuery(con, "UPDATE election_stats SET ballots_polling = '3210' WHERE wd22cd = 'E05011116' ") # South Bermondsey, Southwark
  
  
  
  dbDisconnect(con)
  
  
}

get_party_page_stats <- function(party) {
  fl <- "data/London 2022 Wards.xlsx"
  prev_data <- read_excel(fl, "Candidates")
  ward_stand <- prev_data |> 
    summarise(.by = c(WD22CD, LAD22CD, Borough, `Party code`), v = sum(Votes), n = n()) |> 
    mutate(stand = v / n) 
  
  boro_tots <- ward_stand |> 
    summarise(.by = c(LAD22CD, Borough), tot = sum(stand))
  
  tbl_22 <- ward_stand |> 
    filter(`Party code` == party) |> 
    summarise(.by = LAD22CD, st = sum(stand) ) |> 
    left_join(boro_tots) |> 
    mutate(pp = st / tot) |> 
    select(LAD22CD, Borough, pp22 = pp, st, tot ) |> 
    arrange(LAD22CD)
  
  tbl_22$Borough[which(tbl_22$LAD22CD == "E09000020")] <- "Kensington and Chelsea"
  
  
  norm <- calculate_to_ward() |> 
    mutate(perc = round(perc*100, 2))
  
  sums <- norm |> summarise(.by = LAD22NM, s = sum(val))
  
  sv <- norm |> 
    filter(party_code == party) |> 
    summarise(.by = c( LAD22NM), v = sum(val) ) |> 
    left_join(sums) |> 
    mutate(p = v / s) 
  
  tbl <- tbl_22 |> 
    left_join(sv |> select(Borough = LAD22NM, pp26 = p)) |> 
    select(LAD22CD, Borough, pp26, pp22) |> 
    mutate(diff = round((pp26 - pp22)*100, 2), gain = pp26 > pp22) |>
    mutate(pp26 = round(pp26*100, 2),
           pp22 = round(pp22*100, 2)) |> 
    arrange(LAD22CD)
  
  ov26 <- round((sum(sv$v) / sum(sv$s))*100, 2)
  ov22 <- round((sum(tbl_22$st) / sum(tbl_22$tot))*100, 2)
  
  ## overall %: this year and last
  # overall_perc26
  # overall_perc22
  ## gain/loss in boroughs - high/low 
  # boro_tbl
  ## highest/lowest wards
  # high_wards
  # low_wards
  
  hw <- head(norm |> filter(party_code == party) |> arrange(desc(perc)), n = 5)
  lw <- head(norm |> filter(party_code == party) |> arrange(perc), n = 5)
  
  
  list(overall_perc26 = ov26, overall_perc22 = ov22,
       boro_tbl = tbl, high_wards = hw, low_wards = lw)
  
  
  
  
  
}

run_party_page_statistics <- function() {
  con_stats <- get_party_page_stats("CON")
  lab <- get_party_page_stats("LAB")
  ld <- get_party_page_stats("LD")
  gre <- get_party_page_stats("GRE")
  ruk <- get_party_page_stats("RUK")
  save(con_stats, lab, ld, gre, ruk, file = "data/party_pages_stats.RData")
}


convert_to_numeric_integer <- function(x) {
  x[which(is.na(x))] <- 0
  x <- str_replace_all(x, "\\.([0-9]+)", "")
  as.numeric( str_replace_all(x, "[^0-9]", "")) 
}



calculate_to_ward_2022 <- function() {
  cnd22 <- read_csv("data/candidate_level_cleaned_2022.csv")
  prty22 <- read_csv("data/party_lookup.csv")
  prty26 <- read_csv("data/party_codes.csv")
  cnd22 <- cnd22 |> left_join(prty26, by = c(party = "ward_party_name"))
  
  dat22 <- cnd22 |>
    summarise(
      .by = c(
        WD22CD,
        ward,
        borough,
        official_party_name,
        party_code
      ),
      n = n(),
      val = mean(votes, na.rm = TRUE),
      tot = sum(votes, na.rm = TRUE)
    ) |>
    ungroup()
  
  
  # Calculate the total of the party-level values for each ward.
  #
  # This gives us the denominator used to calculate each party's share.
  
  unique(ydat22$party_code)
  codes <- c("LAB", "CON", "LD", "GRE", "REA", "IND")
  ydat22$party_code[which(!ydat22$party_code %in% codes)] <- "OTH"
  
  br_dat <- summarise(ydat22, .by = c(borough), x = sum(val)) 
  
  # ydat is returned implicitly.
  ydat22 |> 
    summarise(.by = c(borough, party_code), v = sum(val)) |> 
    left_join(br_dat, by = "borough") |> 
    mutate(p = ((v / x)*100))|>
    mutate(p = round(p, 1))|>
    select(borough, party_code, p) |> 
    pivot_wider(names_from = party_code, values_from = p) |> 
    select(borough, CON, LAB, LD, GRE, REA, IND, OTH)
  
}
