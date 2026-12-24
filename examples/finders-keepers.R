# The sample report. Run from the repo: Rscript examples/finders-keepers.R
# Every number that comes from the data is worked out here. The 2024 figures on
# discovery and ownership are typed in from the official release named below.
library(riff)

finds <- tuesday("2026-12-22")$treasure
nicer <- c("Yorkshire, North" = "North Yorkshire", "Yorkshire, East" = "East Yorkshire", "Wiltshire and Swindon" = "Wiltshire, Swindon",
           "Buckinghamshire and Milton Keynes" = "Bucks, Milton Keynes", "Cambridgeshire and Peterborough" = "Cambs, Peterborough",
           "Lincolnshire, North and North East" = "N and NE Lincolnshire")
finds$Area <- ifelse(finds$Area %in% names(nicer), nicer[finds$Area], finds$Area)

count <- function(x) format(x, big.mark = ",")
words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")
data_from <- "DCMS and British Museum, via TidyTuesday"
release <- "DCMS, Reported Treasure Finds 2024 and 2025, December 10, 2026"

years <- aggregate(n ~ Year, finds, sum)
in_year <- function(y) years$n[years$Year == y]
growth <- round(100 * (in_year(2025) / in_year(2024) - 1))

areas <- aggregate(n ~ Area, finds[finds$Area != "Unknown", ], sum)
areas <- areas[order(-areas$n), ]
half <- which(cumsum(areas$n) >= sum(finds$n) / 2)[1]

wide <- tapply(finds$n, list(finds$Area, finds$Year), sum)
norfolk_led <- sum(apply(wide, 2, function(y) y["Norfolk"] == max(y)))
span <- data.frame(Area = rownames(wide), then = rowSums(wide[, c("2012", "2013", "2014")]), now = rowSums(wide[, c("2023", "2024", "2025")]))
moved <- span[order(span$then - span$now), ]
moved <- rbind(head(moved, 6), tail(moved, 4))
stopifnot(sum(span$now - span$then <= max(tail(moved, 4)$now - tail(moved, 4)$then)) == 4) # no ties left out
hampshire <- span[span$Area == "Hampshire", ]

ended <- data.frame(what = c("Returned", "Acquired", "Undecided", "Donated", "Not treasure"), n = c(835, 364, 198, 88, 52))
stopifnot(sum(ended$n) == in_year(2024))

cover <- years$n[match(1998:2025, years$Year)]
names(cover) <- 1998:2025

top <- areas$Area[1:10]
recent <- sum(colnames(wide)[apply(wide[top, ], 1, which.max)] %in% c("2024", "2025"))
grid <- finds[finds$Area %in% top & finds$Year >= 2016, ]
grid <- grid[order(match(grid$Area, top)), ]

report <- riff("Finders keepers", "Treasure finds in England, Wales and Northern Ireland, and who ends up with them",
               author = "Sami Kirberg", date = "December 2026", cover = cover,
               cover_note = "Reported treasure finds a year, 1998 to 2025. The gap is 2009 to 2011, which the dataset leaves out.") |>

  glance(setNames(c(
    paste0("treasure finds were reported in 2025, the most since records began and ", growth, "% more than in 2024. The 2025 count is provisional."),
    "of 2024 finds were made by metal detecting. Only about 1% of people aged 16 or over in England say they went detecting in the past year.",
    paste0("areas account for half of all the finds in this data, which starts in 1998. Norfolk alone has ", count(areas$n[1]), "."),
    "of 2024 cases went back to the finder or the landowner, because no museum took them."),
    c(count(in_year(2025)), "96%", half, "54%"))) |>

  chapter("People are finding more treasure than ever", paste0(
    "In 1998, the first year in this data, people reported ", in_year(1998), " treasure finds. In 2025 they reported **", count(in_year(2025)),
    "**, close to ", words[round(in_year(2025) / in_year(1998))], " times as many.\n\n",
    "The rise has come in steps. Finds went from ", in_year(2002), " in 2002 to ", in_year(2003), " in 2003, passed 1,000 in 2014, dipped in 2020 and 2021, and have now set two records in a row.")) |>
  exhibit(chart_columns(years, "Year", "n", label = c(1998, 2003, 2019, 2025)), "Reported finds set records in 2024 and again in 2025",
          unit = "Reported treasure finds a year, 1998 to 2025", source = data_from, note = "2025 is provisional. The dataset has no figures for 2009 to 2011.", height = 4.2) |>

  chapter(paste("Half of it comes from", words[half], "places"), paste0(
    "Treasure is not spread evenly. ", tools::toTitleCase(words[half]), " areas hold ", round(100 * sum(areas$n[1:half]) / sum(finds$n)),
    "% of the ", count(sum(finds$n)), " finds in this data, and the top five hold ", round(100 * sum(areas$n[1:5]) / sum(finds$n)), "%.\n\n",
    "Norfolk is in front with ", count(areas$n[1]), ", more than one find in every ten. Next is Suffolk, its neighbor, with ", count(areas$n[2]), ".")) |>
  exhibit(chart_bars(areas, "Area", "n", loud = areas$Area[1:half], top = 15), paste(tools::toTitleCase(words[half]), "areas have more finds than everywhere else combined"),
          unit = "Reported treasure finds by area, total for 1998 to 2025, top 15", source = data_from,
          note = "No figures for 2009 to 2011. Some boundaries and area names changed after 2008.", height = 4) |>

  chapter("In 2025, Hampshire took the lead from Norfolk", paste0(
    "Norfolk had the most finds in ", norfolk_led, " of the ", nrow(years), " years on record here. Hampshire beat it by ", wide["Hampshire", "2019"] - wide["Norfolk", "2019"], " in 2019 and by ",
    wide["Hampshire", "2025"] - wide["Norfolk", "2025"], " in 2025.\n\n",
    "Hampshire reported ", wide["Hampshire", "2012"], " finds in 2012 and ", wide["Hampshire", "2025"], " in 2025. Norfolk stayed close to where it was, going from ", wide["Norfolk", "2012"], " to ", wide["Norfolk", "2025"], ".")) |>
  exhibit(chart_lines(finds[finds$Area %in% top, ], "Year", "n", "Area", loud = c("Hampshire", "Norfolk")), "Norfolk led for two decades, then Hampshire caught up",
          unit = "Reported treasure finds a year, ten areas with the most finds", source = data_from, note = "2025 is provisional. Lines break where the dataset has no figures.", height = 2.85) |>
  shout(paste0("Hampshire went from ", sum(finds$n[finds$Area == "Hampshire" & finds$Year == 2012]), " finds in 2012 to ", sum(finds$n[finds$Area == "Hampshire" & finds$Year == 2025]), " in 2025.")) |>
  say(paste0("One good year can be luck, so the next chart adds up three years at each end. Hampshire still comes out on top, with about ", round(hampshire$now / hampshire$then, 1),
             " times as many finds in the later years. Wiltshire and Shropshire grew fast too.\n\nNot everywhere did. The Isle of Wight and northern Lincolnshire report fewer finds than they used to.")) |>
  exhibit(chart_change(moved, "Area", "then", "now", when = c("2012 to 2014", "2023 to 2025"), loud = "Hampshire"), "Hampshire added more finds than anywhere else",
          unit = "Reported treasure finds, three-year totals, six biggest rises and four biggest falls", source = data_from, note = "2025 is provisional.", height = 2.4) |>
  exhibit(chart_grid(grid, "Year", "Area", "n"), paste(tools::toTitleCase(words[recent]), "of the top ten had their best year in 2024 or 2025"),
          unit = "Reported treasure finds a year, top ten areas since 1998. Dark is each area's best year of all.", source = data_from, note = "2025 is provisional.", height = 2.5) |>

  chapter("More than half goes back to the finder or landowner", paste0(
    "By law, treasure has to be reported, and museums get the first chance to acquire it. More often than not, they pass.\n\n",
    "Of the ", count(in_year(2024)), " cases from 2024, **835** were disclaimed, which means they were returned to the finder or the landowner. Museums acquired 364 and were given 88 more.")) |>
  exhibit(chart_dots(ended, "what", "n"), "Museums passed on 835 of 2024's 1,537 cases",
          unit = "One dot for each reported treasure case in 2024", source = release,
          note = "Acquired includes finds a museum has asked for but not yet received. Undecided cases were still open in December 2026.", height = 2.8) |>
  shout("Museums took, or asked for, 29% of 2024's cases.") |>

  chapter("What to take from it", paste0(
    "**If you find something, report it.** Not reporting treasure is an offense. And in 2024, more cases went back to the finder or landowner than went to museums.\n\n",
    "**If you run a museum, expect more to look at.** Finds rose ", growth, "% in 2025 alone, and every case needs a yes or a no.\n\n",
    "**If you study this, start with Hampshire.** Its finds climbed while Norfolk's held steady, and these counts can't say why.")) |>
  sources(paste0(
    "**What counts as a find.** One find can be a single object or a whole hoard, as long as part of it may meet the legal definition of treasure. The ", count(in_year(2024)), " finds in 2024 held 13,926 objects and coins.\n\n",
    "**What these numbers can't say.** They count reports, not everything in the ground. More finds could mean more people looking, more people reporting, or better luck. This data doesn't show which.\n\n",
    "**What's missing.** Scotland has its own system and isn't included. The dataset has no figures for 2009, 2010 or 2011. The 2025 figures are provisional and will be finalized in 2027.\n\n",
    "**Where it comes from.** The counts by area and year are official statistics from the Department for Culture, Media and Sport and the British Museum, as shared by TidyTuesday on December 22, 2026, in a dataset curated by Nicola Rennie. The 2024 details on detecting and ownership come from the official release, *Reported Treasure Finds 2024 and 2025*, published December 10, 2026. Contains public sector information licensed under the Open Government Licence v3.0."))

save_report(report, "examples/finders-keepers.pdf")
save_report(report, "examples/pages/finders-keepers.png")
