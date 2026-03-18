colnames(authoritarian_counts)
category_map <- c(
  "Appellate.court..or.judge.on.court..Judges.or.Magistrates." = "Judiciary",
  "Armed.Forces..Military..Navy..National.Guard." = "Military & Law Enforcement",
  "Businessman.businesswoman..or.a.collective." = "Business & Economic Actors",
  "Cabinet.Member.s..Secretary.of.State..Minister.of.Finance." = "Executive & Government Leadership",
  "Candidate.for.federal.office..Presidential.or.legislative.candidates." = "Candidates",
  "Candidate.for.local.city.town.county.municipal.office..Municipal.candidate." = "Candidates",
  "Candidate.for.state.provincial.office..Gubernatorial.candidate." = "Candidates",
  "Citizens.voters.the.public..not.organized.through.interest.or.other.group..Electorate." = "Public & Vulnerable Groups",
  "Civil.society..organization..or.a.collective.of.them." = "Civil Society & Advocacy",
  "Criminal.organizations..Cartels..mafias." = "Threat Actors",
  "District.or.federal.lower.court..or.judge.on.court..District.Court." = "Judiciary",
  "Domestic.corporations" = "Business & Economic Actors",
  "Domestic.NGOs..ACLU..Planned.Parenthood." = "Civil Society & Advocacy",
  "Domestic.terrorist..or.terrorist.organization..KKK." = "Threat Actors",
  "Federal.elected.official..Senator..Congresswoman." = "Elected Officials",
  "Foreign.country..or.a.set.of.countries." = "Foreign & International Actors",
  "Foreign.leader..Presidents..Prime.Ministers..Kings.Queens." = "Foreign & International Actors",
  "Foreign.terrorist..or.terrorist.organization..Al.Qaeda..ISIS." = "Threat Actors",
  "Former.federal.elected.official..Former.Presidents.or.Prime.Ministers." = "Elected Officials",
  "Former.local.city.town.county.municipal.elected.official..Former.mayors." = "Elected Officials",
  "Former.state.provincial.elected.official..Former.governors." = "Elected Officials",
  "Head.of.State..President..Prime.Minister..King.Queen." = "Executive & Government Leadership",
  "Highest.court..or.justice.on.highest.court..Supreme.Court.justice." = "Judiciary",
  "Interest.group.PAC.union..NRA." = "Civil Society & Advocacy",
  "International.intergovernmental.organization..UN..World.Bank..EU." = "Foreign & International Actors",
  "Journalist..Individual.or.a.collective." = "Media & Information",
  "Judiciary" = "Judiciary",
  "Legislature.Parliament" = "Legislative Bodies",
  "Local.law.making.body" = "Legislative Bodies",
  "Local.city.town.county.municipal.elected.official..Mayors." = "Elected Officials",
  "Media.organizations..The.New.York.Times..CNN..Fox.News." = "Media & Information",
  "Migrants.refugees..incoming..in.transit..outgoing..or.returning." = "Public & Vulnerable Groups",
  "Minority.Group" = "Public & Vulnerable Groups",
  "Multinational.corporations..Apple..Coca.Cola..Amazon..P.G." = "Business & Economic Actors",
  "National.legislature..Congress..Senate..House..Deputies..etc." = "Legislative Bodies",
  "Non.elected.federal.officials.or.staff..from.agencies..political.appointees." = "Executive & Government Leadership",
  "Non.elected.public.or.cultural.figure..media.commentator..religious.leader..actress." = "Media & Information",
  "Non.elected.state.provincial.or.local.city.town.county.municipal.official.or.staff..Local.cabinets.and.agencies." = "Executive & Government Leadership",
  "Opposition.Opposition.Leaders" = "Executive & Government Leadership",
  "Other" = "Miscellaneous",
  "Police..Federal..local." = "Military & Law Enforcement",
  "Religious.institutions..Catholic.Church." = "Civil Society & Advocacy",
  "Ruling.Party" = "Executive & Government Leadership",
  "Social.Media.platforms..Meta..X..TikTok." = "Media & Information",
  "Social.movement.protest.group..or.individual.activists.movement.s.leader.s..BLM..Occupy.Wall.Street." = "Civil Society & Advocacy",
  "State.legislature" = "Legislative Bodies",
  "State.or.local.level.campaign..for.a.referendum..etc.." = "Candidates",
  "State.province.high.court..or.judge.on.court..State.Court." = "Judiciary",
  "State.province.local.lower.court..or.judge.on.court..Local.Court." = "Judiciary",
  "State.provincial.elected.official..Governors..state.legislators." = "Elected Officials",
  "The.Government" = "Executive & Government Leadership",
  "Union.leader..UAW.leader.s." = "Civil Society & Advocacy",
  "Universities..Colleges..Professors..Students." = "Academic & Knowledge Institutions",
  "Watchdog..Electoral.Institutes." = "Civil Society & Advocacy"
)


library(tidyverse)

library(tidyverse)

authoritarian_counts_grouped <- authoritarian_counts  %>%
  pivot_longer(
    cols = names(category_map),   # selects all your actor columns
    names_to = "actor",
    values_to = "value"
  ) %>%
  mutate(category = category_map[actor]) %>%  # map to category
  group_by(year,Country, ISO, category,v2x_polyarchy) %>%
  summarise(total = sum(value, na.rm = TRUE), .groups = "drop")


authoritarian_counts_grouped <- authoritarian_counts %>%
  pivot_longer(
    cols = names(category_map),
    names_to = "actor",
    values_to = "value"
  ) %>%
  mutate(category = category_map[actor]) %>%
  group_by(year, Country,ISO, category, v2x_polyarchy) %>%
  summarise(total = sum(value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from = category,
    values_from = total
  )
