# Review points: PLEASE CHECK AND CONFIRM

Every place where the build asks a person to look and confirm: 116 review points in scripts 01 to 14 (Version 2.0). README.md (section 2) says how they work. In short: read the table against **Look for**; if it is right, type `confirm("R03-07")` (a note is optional: `confirm("R03-07", note = "...")`); `review_status()` lists what is left; `review_show("R03-07")` prints a point again without re-running its block. A confirmation holds for exactly the numbers you saw: if a later build changes them, the point asks again.

`<last quarter>` is the panel's last quarter (2026Q1 or later); `<build>` a build's name. Each point's table is also saved as `data/master_work/reviews/<id>.csv` when it is shown, and in the build folder's `reviews/` when 13_freeze.R writes the build. Version 2.0 renumbered the last scripts: the points of 12_reconcile, 13_freeze and 14_diff were R09, R10 and R11 in the 9 December version; a sign-off made under an old id does not carry over (the new id asks once).

| script | points | about |
|---|---|---|
| `01_setup.R` | 4 | the inputs and the settings |
| `02_counties.R` | 7 | the county table: codes, rural flags, population |
| `03_callreport.R` | 27 | the Call Report panel from 2000: universe (June and December only before 2003), county fill and the 2000s county codes, outcomes, entry and exit, penetration |
| `04_sites.R` | 17 | offices and ATMs: files, placing every site in a county; FOICU from 2000 and the TOM codes |
| `05_banks.R` | 9 | FDIC Summary of Deposits bank offices from 2000; banks entering and leaving every county (RQ15) |
| `06_access.R` | 6 | tracts and distances |
| `07_coverage.R` | 9 | adjacency and the coverage definitions (the answer book) |
| `08_census.R` | 7 | the ACS fields |
| `09_exits.R` | 7 | how credit unions ended, and difficulty and recovery (RQ16, exits.R) |
| `10_local_economy.R` | 6 | the local economy of every county and year (M11) |
| `11_membership.R` | 6 | tracts, penetration, members per resident, constructed potential members (membership.R) |
| `12_reconcile.R` | 6 | cross-table agreement and the anchors |
| `13_freeze.R` | 3 | the build's checks, before it is written |
| `14_diff.R` | 2 | what moved since the published build |
| **all** | **116** | |

## 01_setup.R (4)

**R01-01** (block M0.5): The panel file this build reads  
*Look for:* the newest OCE panel, for the quarter you mean to build, saved on the date of the OCE update; size about 4.8 GB (4.76 GB for the 2026Q1 file; a newer quarter a little larger)

**R01-02** (block M0.6): The build-wide settings  
*Look for:* charter types 1 and 2; first year 2000 (Version 2.0); June and December only before 2003; asset floor 0; reference quarter 2026Q1; access from 2013Q1; SOD from 2000; FOICU from 2000Q2; ATMs from 2012Q4; reach periods 2013Q1 2019Q4 2026Q1; AG_FILE the latest all_in.dta and present; STOP_ON_FAIL FALSE in this developer version

**R01-03** (block M0.7): Every single input file: present, size, date  
*Look for:* every line present, except the optional ones (AgLending, BEA, FHFA: their columns stay empty without them) and the two tract files when CENSUS_API_KEY is set (11 asks the API and saves them); the dates are the vintages you mean (ERS 2024 codes, Census 2020-2024, the 7 Oct list)

**R01-04** (block M0.7): The quarterly and yearly files  
*Look for:* nothing missing (01b_get_raw_files.R fills gaps); branch from 2010Q3, FOICU from 2000Q2 (June and December before 2003), ATM from 2012Q4, all to the panel's quarter; SOD every year from 2000 to last year

## 02_counties.R (7)

**R02-01** (block M1.1): 2024 Urban Influence Codes: counties per code  
*Look for:* nine codes; rural = 1 exactly for codes 3, 6, 7, 8 and 9; the 50 states + DC column matches ERS's published 2024 table (M1.7 also tests it)

**R02-02** (block M1.2): Counties of the 50 states + DC with no 2013 code  
*Look for:* only Connecticut's nine planning regions (091x0) and Alaska's 02063 and 02066 (time series use the folded 02261, which has its 2013 code)

**R02-03** (block M1.3): ERS County Typology 2025: each flag, its source attribute, counties flagged  
*Look for:* taken_from filled for every type the 2025 edition publishes, and each flag taken from the attribute you expect (farming from High_Farming_2025, and so on); an empty taken_from means the file has no such attribute: housing_stress was a 2015-edition type, so check the ERS documentation before relying on it; farming-dependent a few hundred counties (444 in the 2015 edition); the other types a few hundred each

**R02-04** (block M1.6): County rows by scope and rural flag  
*Look for:* state_or_dc: 1,557 rural = the 1,556 rural counties + the folded Alaska row 02261 (Chugach and Copper River are both rural), and 1,588 others: 3,145 rows = 3,144 county equivalents (Connecticut as its 9 planning regions) + 02261; puerto_rico: 78 municipios (7 rural on the 2024 codes); island_area: the rows ERS classifies

**R02-05** (block M1.6): Population and land area by scope (numbers_summary)  
*Look for:* state_or_dc: pop2020 about 331.4 million (2020 Census) and pop2024 about 340.1 million (2024 estimate), no empty rows; pop2010 and pop2019 empty on 11 rows -- Connecticut's 9 planning regions (those estimates use its 8 old counties) and Chugach and Copper River (their older numbers sit on the folded row 02261, left out here) -- so their totals lack Connecticut: about 305.7 and 324.7 million (US 309.3 and 328.2 million less about 3.6 million); no zero or negative land area; Puerto Rico and the island areas: no Census estimates (empty), only pop2020 where ERS carries it

**R02-06** (block M1.7): Rural counties by adjacency class, and every county by Fed community class  
*Look for:* the adjacency classes add up to 1,556; the Fed classes add up to every county of the 50 states + DC and follow geography.R (UIC 1 urban, 2 miles; UIC 4 suburban, 5 miles; every other code rural, 10 miles)

**R02-07** (block M1.7): Counties and rural counties per state (50 states + DC, 2024 and 2013 codes)  
*Look for:* no rural county in Connecticut, DC, New Jersey or Rhode Island; the large rural states (Texas, Georgia, Kansas, Kentucky, Missouri, Nebraska, ...) lead; no state's rural count jumps implausibly between the 2013 and 2024 codes

## 03_callreport.R (27)

**R03-01** (block M2.1): The columns read from the panel, and how full each is in its last quarter  
*Look for:* every required column in the panel and close to 100% full; the optional columns you rely on (dep_tot, lns_mbl_part723, outcome, reason, join_number_pointer) present; exit fields are mostly empty (only exits carry them)

**R03-02** (block M2.2): The raw panel: rows, quarters and credit unions per year (every charter type)  
*Look for:* 2000 to the last year; 4 quarters in every year from 2003; in 2000-2002 either 2 (June and December: small credit unions filed only then) or 4 with far fewer rows in March and September (only the larger credit unions filed then) -- the universe gate keeps only June and December before 2003; credit_unions counts every credit union seen in the year, type 3 included: about 10,600-10,700 in 2000 (10,316 of types 1 and 2 at December 2000), about 7,500-7,700 in 2010, falling steadily to about 4,300-4,400 in 2026 (2026Q1 alone: 4,250 of types 1 and 2 + 86 of type 3 = 4,336); rows about 4 x credit_unions in a full year from 2003 (2 x before); no year with a sudden drop or jump

**R03-03** (block M2.3): Charter types before the gate (reference quarter) and after it (last quarter)  
*Look for:* before the gate at 2026Q1: type 1 about 2,672, type 2 about 1,578, type 3 (privately insured) 86; after the gate: types 1 and 2 only

**R03-04** (block M2.4): Rows with a blank county code, by quarter, BEFORE the fill  
*Look for:* about 100 rows in each of 2020Q2, 2020Q3, 2020Q4 and 2021Q1 (the known OCE gap) and none, or a handful, anywhere else

**R03-05** (block M2.4): Fills where the county before and after the gap disagree (the earlier county is used)  
*Look for:* few rows; for two or three of them, NCUA's credit union locator or the call report confirms the earlier county was the headquarters during the gap

**R03-24** (block M2.5): Credit unions reporting a county code of an Alaska area split in 2007-2008, and the county each is given  
*Look for:* a handful at most (Southeast Alaska), each with its old code only up to 2007 or 2008; new_fips is the code it reports itself afterwards (later_fips), or the larger successor (02105, 02195, 02198) if it left before the split

**R03-06** (block M2.5): Rows dropped because the headquarters county is unknown, by reason  
*Look for:* none, or a handful (under 0.1% of rows, L3-CR-09; under 0.5% in every quarter, L3-CR-19); every reason understood. The rows are in the work folder: 03_cr_dropped_unclassified.csv

**R03-07** (block M2.5): Rural credit unions by quarter, 2019Q4-2022Q2 (around the blank county codes)  
*Look for:* a smooth decline with no dip of about 30 in 2020Q2-2021Q1; rural_est (assets of $1m or more) 565 at 2020Q1 and 549 at 2022Q1, as in v1

**R03-08** (block M2.6): Credit unions per quarter (types 1 and 2): fourth quarters, the first and the last  
*Look for:* the number of federally insured credit unions NCUA publishes for each December (10,316 at 2000Q4, 8,695 at 2005Q4, 7,339 at 2010Q4 ... 4,287 at 2025Q4; R03-20 checks every year); a decline of 3-4% a year; the first quarter 2000Q2; ratio to neighbours close to 1

**R03-09** (block M2.7): Winsorising bounds of the five outcome measures (1st and 99th percentile)  
*Look for:* plausible bounds in percent: asset, member and loan growth roughly -20 to +50; net worth ratio roughly 5 to 40 (small credit unions hold the most capital); ROA roughly -3 to +3; nothing absurd (a bound of +1,000% means a unit or a zero-denominator problem)

**R03-10** (block M2.7): The money and ratio columns at the snapshot quarters (numbers_summary, before winsorising)  
*Look for:* no negative assets, members, loans or deposits; few zeros; the max of assets_tot and of members is Navy Federal's, the largest credit union by far (on the order of $200 billion and 14 million members in 2025-26) -- a max several times that means a unit or a duplicate problem; net worth ratio median about 10-12%; ROA median between about 0 and 1%; growth rates (annual, on the same quarter a year earlier) empty through the first year of the panel (2000), in 2003Q1 and 2003Q3 (no March or September report a year before), and for credit unions in their first year; medians a few percent, min and max believable; in 2000 every amount smaller (about $440 billion of assets and 80 million members across the system)

**R03-11** (block M2.7): Totals and medians at every fourth quarter (types 1 and 2)  
*Look for:* each line matches NCUA's figures for that December (for example about $440 billion of assets and 80 million members in 2000, about $2.3 trillion and about 140 million in 2024); totals grow smoothly; no year where a median jumps tenfold (a unit change)

**R03-27** (block M2.8): Penetration (members / potential members) and members per full-time employee, every fourth quarter (numbers_summary over credit unions)  
*Look for:* members_pot_valid empty where members_pot is missing or under 100 (membership.R); penetration mostly between 0.01 and 0.6, median around 0.1-0.2, with a long right tail -- above 1 is implausible (11_membership.R lists them); very small values for community charters with a field of millions; members per full-time employee median about 300-400, empty where fte is 0 or missing; nothing negative

**R03-12** (block M2.8): Size bands at <last quarter> by rural flag  
*Look for:* every band filled; most rural credit unions are under $100 million; the bands add up to the credit unions of the last quarter

**R03-13** (block M2.9): Farm loans every fourth quarter from 2017 (AgLending)  
*Look for:* farm loans growing smoothly to about $4.29 billion at 2026Q1 (RQ6); about the same number of lenders each year; delinquency and charge-offs zero before 2022 (not collected) and small after

**R03-14** (block M2.10): cu: credit unions by lifecycle, and the exits' successors  
*Look for:* the four lifecycles add up to every credit union; almost every exit is a merger with a pointer, and the successor is found for 90% or more of them

**R03-15** (block M2.10): Exits by outcome and reason code (with the Stata labels)  
*Look for:* mergers dominate; liquidations and purchase-and-assumptions are few; every code has a label; few exits with no outcome code

**R03-16** (block M2.11): Charter conversion pairs by the entrant's first year  
*Look for:* about 15 pairs a year, nearly all in the same county (v1 RQ7: 231 pairs, 217 in the same county); every pair is in conversion_pairs: View() a few and check them against NCUA's charter conversions

**R03-17** (block M2.11): Entrants by type (rural_1 = rural headquarters at first report)  
*Look for:* v1, RQ7: 27 rural entrants = 4 start-ups + 22 conversions + 1 unexplained; nationally, conversions far outnumber start-ups; few unexplained

**R03-18** (block M2.11): EVERY rural entrant  
*Look for:* each entry type is right for that credit union (a start-up opened the year of its first report or the year before; a conversion has a predecessor in conversion_pairs); look up the unexplained ones by hand

**R03-25** (block M2.11): Entrants by year of first report and type (every size; rural_1 = rural headquarters at first report)  
*Look for:* from the panel's first year to the last; charter conversions the largest group every year; a handful of start-ups a year in the 2000s (RQ14: about 200-300 de novo charters from 2000 to 2016 in all), fewer after 2010 (v1, RQ7: 4 rural start-ups since 2010); 'returned' only if a credit union reported before 2000 (none when the panel starts in 2000)

**R03-26** (block M2.11): Entries from 2010Q2 to 2026Q1 in this build vs v1 (whose panel started in 2010)  
*Look for:* close to v1 but not always equal: a credit union v1 counted as an entrant may, in a panel from 2000, have been present before 2010 (v1 called it 'returned'; here it entered earlier, or never left), and a 2010 entrant's predecessor may now be found in 2009; each difference should be one of those. Setting first_year to 2010 in universe.R gives exactly v1's numbers (the sandbox tests check it)

**R03-19** (block M2.11): Exits by year of last report (rural_1 = rural at last report)  
*Look for:* about 300-350 exits a year nationally in the 2000s and 150-300 in the 2010s (the count falls from 10,316 in December 2000 to 7,339 in December 2010 and 4,287 in December 2025), mostly mergers; rural exits about 20-40 a year (293 over 2011-2025 in v1); the last year is partial; charter conversions are in these counts (09_exits.R takes them out)

**R03-20** (block M2.12): Credit unions at each year end: this build vs v1 (RQ10)  
*Look for:* difference 0 in every year that has a v1 number

**R03-21** (block M2.12): How full every column of cr is, year by year (% of rows with a value)  
*Look for:* 100 in every year for the keys, the county, the rural flags, assets, members, net worth, ROA and loans; each other column starts and stops where you know it does (growth empty in a credit union's first year; farm loans from 2017; delinquency of farm loans from 2022); no column that drops to 0 in one year and comes back

**R03-22** (block M2.13): The rural credit unions under $1 million, and those in the territories, at 2026Q1  
*Look for:* 11 under $1 million and 7 in the territories (5 in the Virgin Islands, 2 in Guam), as on 7 Oct; charter types 1 and 2 only; assets as you know them

**R03-23** (block M2.13): Rural under the 2024 and the 2013 codes at 2026Q1 (est_sample TRUE = $1m or more)  
*Look for:* v1: 474 rural on the 2024 codes (463 with $1m or more); on the 2013 codes 496 every size and 484 with $1m or more; 437 rural on both, 47 on the 2013 codes only. A credit union in Kusilvak AK or Oglala Lakota SD now gets its 2013 code through the old county code (v1 left it empty), so 496, 484 and 437 can come out one or two higher: the table just below lists those credit unions; any other difference from v1 needs an explanation; 'no 2013 code' only where the 2013 file has no such county (the territories; a county created since 2013: Connecticut's planning regions, Alaska's Chugach and Copper River)

## 04_sites.R (17)

**R04-01** (block M3.1): The branch files: rows, the county column used, cycle dates agreeing with the file name (%), the site flags  
*Look for:* one file a quarter from 2010Q3 to the last; rows changing slowly, around 21,000 in the early 2010s (v1: 20,801 offices of $1m+ credit unions at 2013Q1) and 22,829 in the public 2026Q1 file; no quarter far from its neighbours; date_agrees_pct 100; the files from 2019Q1 carry the four site flags

**R04-02** (block M3.1): Sites per quarter: sites, headquarters, credit unions (fourth quarters and the last; every charter type)  
*Look for:* headquarters equal to credit unions, one each, in every quarter; sites per credit union rising slowly (consolidation); corporate offices outnumber headquarters (5,394 vs 4,329 in the public 2026Q1 file: SiteTypeName is not the headquarters flag); abroad small (offices on overseas military bases: tens, not hundreds)

**R04-03** (block M3.3): Site-quarters matched to a county at each crosswalk spelling level  
*Look for:* most site-quarters match at level 1 (the crosswalk's main spelling); each later level adds fewer; the levels together place nearly every domestic site-quarter (what is left goes to the next steps)

**R04-04** (block M3.5): Site-quarters moved from a county to the independent city of the same name (by ZIP)  
*Look for:* only county / independent-city pairs of the same name: Virginia's (Fairfax, Franklin, Richmond, Roanoke), Baltimore (MD) and St. Louis (MO); for one or two moves, the office's street address is indeed in the city

**R04-05** (block M3.8): (state, county name, ZIP) that no step could place  
*Look for:* few lines; each one really cannot be placed (an unknown county, a county name and ZIP that disagree); none that a person can place by eye -- if one can, say so and the rule gets fixed

**R04-06** (block M3.8): Every site-quarter by where it ended up, and how its county was found  
*Look for:* over 99.9% of domestic site-quarters matched; abroad and island areas small; nearly all counties found by the crosswalk spelling, then a few by Connecticut regions, independent cities, the nearest quarter and the ZIP

**R04-07** (block M3.9): FOICU vs cr: credit unions of type 1 and 2 (fourth quarters and the last)  
*Look for:* difference 0, or a handful, in every quarter; type 3 (privately insured, out of the universe) falling slowly, to 86 at 2026Q1 (v1)

**R04-17** (block M3.9): TOM codes (type of field of membership) of universe credit unions in the last FOICU quarter, <last quarter>  
*Look for:* most federal credit unions community (0, 66, 77) or occupational (single or multiple common bond); 99 = a state charter (its field is not coded by NCUA: most type 2 credit unions); rural credit unions mostly community charters; every code has a label from tom_codes.csv -- a line 'code not in tom_codes.csv' needs a row there. The labels come from two industry guides, not from NCUA: if they are right, set confirmed to TRUE in tom_codes.csv

**R04-08** (block M3.10): How the domestic site-quarters were located  
*Look for:* over 99% at a ZIP centre; the rest at the county's internal point; 'not located' only for the unmatched

**R04-09** (block M3.11): The ATM files: rows, the county column, cycle dates agreeing with the file name (%), status  
*Look for:* one file a quarter from 2012Q4 to the last, every one 'read' (none SKIPPED); rows changing slowly, no quarter far from its neighbours (17,588 in the public 2026Q1 file); date_agrees_pct 100

**R04-10** (block M3.11): Offices with an ATM by quarter, and the ATM sites that are not offices (every charter type)  
*Look for:* about 70-75% of offices with an ATM (16,606 of 22,829 in the public 2026Q1 file); ATM sites that are not offices: 982 in the public 2026Q1 file, and no quarter far from its neighbours; atm_only and no_public_function only where the flags exist (182 and 1,866 in 2026Q1); empty before 2012Q4

**R04-11** (block M3.12): Offices of universe credit unions (every size) by rural flag, at the first access quarter and the last  
*Look for:* v1 RQ9 (credit unions of $1m or more): 20,801 offices in 2013Q1 and 22,233 in 2026Q1, of which rural 1,770 and 1,933 (454 headquarters and 1,479 branches); every size is a little more; in v1, 796 of the 1,556 rural counties had an office of a $1m+ credit union at 2026Q1 (760 had none)

**R04-12** (block M3.12): Offices and credit unions per county at the last quarter (numbers_summary, counties with an office)  
*Look for:* rural counties with an office: median 1-2 offices and 1 credit union; urban: a long right tail (the largest metro counties have a few hundred offices); no negative counts; headquarters never more than credit unions

**R04-13** (block M3.12): Offices of universe credit unions per state at the last quarter  
*Look for:* every state, DC and Puerto Rico present; the big states (California, Texas, Michigan, Pennsylvania, New York, Ohio, ...) lead; no rural offices in Connecticut, DC, New Jersey or Rhode Island

**R04-14** (block M3.13): ATM locations in the last ATM quarter, by kind (in_cr = counted)  
*Look for:* most at a branch, then at the headquarters; standalone ATMs and sites missing from the branch file together about 5-6% of the counted rows (982 of 17,588 in the public 2026Q1 file); the not-counted rows (in_cr FALSE) belong to type-3 credit unions (or, rarely, to a credit union missing from cr that quarter)

**R04-15** (block M3.13): ATM locations of universe credit unions (every size) by rural flag  
*Look for:* at_offices + not_at_office = atm_locations; at_offices about three quarters of the offices in the same group (R04-11); standalone ATMs a few percent

**R04-16** (block M3.13): Offices of universe credit unions at the last quarter: with an ATM, only an ATM, no public function  
*Look for:* with_an_atm about 70-75% of offices; only_an_atm under 1% and no_public_function about 8% (they still count as offices: question 4 of 8 Dec); empty if the last branch file has no flags

## 05_banks.R (9)

**R05-01** (block M6.1): The FDIC Summary of Deposits years read  
*Look for:* every year from 2000 to the year before the panel's last year read (L1-BK-02 needs that one); the panel's own year may say MISSING until its survey (as of 30 June) is published and saved -- it matters only for quarters from the second quarter of that year (R06-03 shows the SOD year each access period used); rows rising from about 86,000 offices in 2000 to close to 100,000 around 2009, then falling to under 80,000 in recent years

**R05-02** (block M6.2): SOD rows removed, and the kinds of office kept (latest SOD year)  
*Look for:* the removed rows (if any) are credit unions and offices outside the 50 states, DC and Puerto Rico; in the latest year about 4,400-4,500 headquarters (one per FDIC-insured institution) and most of the rest full-service branches, counted; other full service and limited-service offices a few percent, not counted; no ATMs anywhere (the SOD does not list them)

**R05-07** (block M6.3): Bank branches carrying the county code of an Alaska area split in 2007-2008, and the county each is given  
*Look for:* a few branches in Southeast Alaska before 2008 (none when the SOD starts in 2010); new_fips the code the branch itself carries later, else the larger successor

**R05-03** (block M6.3): How bank branches were located (50 states + DC, every year)  
*Look for:* most at the FDIC's own coordinates (over 90% in the real files); the rest at a ZIP centre; almost none at a county point or not located

**R05-04** (block M6.4): Counted bank offices per year, rural (1) and not (0)  
*Look for:* a steady fall in offices, rural and not; rural counties with a counted bank office: most of the 1,556 (how many have none is the anchor rural_counties_no_bank, R09-05); no year out of line

**R05-05** (block M6.4): Banks, headquarters, offices and deposits per SOD year (50 states + DC, counted offices)  
*Look for:* the FDIC's published SOD totals for each year (institutions, offices, deposits, for the 50 states + DC); headquarters equal to banks, or a handful fewer (a bank whose main office is in Puerto Rico); banks falling from about 9,900 (June 2000) and 7,800 (June 2010) to about 4,400-4,500 (June 2025); deposits growing over the years (about $3.8 trillion in 2000), with a dip around 2023

**R05-06** (block M6.4): Counted bank offices and banks per county, latest SOD year (numbers_summary, counties with an office)  
*Look for:* rural counties: median a handful of offices and a few banks (2-5); urban: a long right tail; full_service_branches never more than bank_branches; banks never more than bank_branches

**R05-08** (block M6.4b): Banks entering and leaving counties, and offices opened and closed, by year: rural (1) and not (0)  
*Look for:* de novo entries frequent before 2009 (about 100-200 new banks a year nationally) and almost none from 2011 to about 2020; most leavers are institutions gone (mergers); offices opened outnumber closed before 2009, closed outnumber opened after; changed hands large in merger waves; counties losing their last bank: a handful a year, mostly rural

**R05-09** (block M6.4b): bank_flows over counties, latest year (numbers_summary)  
*Look for:* no negative numbers; entering and leaving 0 in most counties in a year; bank_offices equal to banks_q's bank_branches county by county (L4-BK-05)

## 06_access.R (6)

**R06-01** (block M7.1): Tracts in the Census population-centre file  
*Look for:* 50 states + DC: tracts 84,414 or a little fewer (the Census Bureau's 2020 tally is 84,414; tracts with no residents can be missing or have population 0) and 331.4 million people (the 2020 Census); Puerto Rico: 981 tracts or a little fewer and about 3.3 million people

**R06-02** (block M7.1): Populated tracts by Fed class and statutory rural flag  
*Look for:* every rural24 tract in the Fed 'rural' class (10 miles); Connecticut's tracts with no Fed class (empty); the rural population about the 2020 figure in 02 (rural_pop2020_millions)

**R06-03** (block M7.3): Each access period: offices, bank offices, SOD year used, median miles  
*Look for:* offices close to the in_cr counts of R04-11 for the same quarter; the SOD year is the latest 30 June at or before the quarter; median miles a few miles for credit unions and about 1-2 for banks, stable from period to period

**R06-04** (block M7.5): Residents with no credit union, no bank, no depository within 10 miles, and with only a credit union (% of residents)  
*Look for:* rural: far more residents without a credit union within 10 miles than without a bank (v1, $1m+ credit unions: 44.7% of rural residents beyond 10 miles at 2026Q1); not rural: a few percent; no-depository always the smallest; the shares move slowly from period to period

**R06-05** (block M7.5): Miles to the nearest credit union office and bank office, rural vs not, latest period (numbers_summary over tracts)  
*Look for:* no negative distances; rural medians several miles for credit unions and a few for banks; maxima under a few hundred miles (remote Alaska); not rural: medians about a mile or two

**R06-06** (block M7.5): County-level residents by 10-mile category, latest period (numbers_summary over counties)  
*Look for:* no negative numbers; residents_no_depository never above the other two; rural counties' mean miles to a credit union larger than to a bank; cu_offices and bank_branches_own in line with R04-12 and R05-06

## 07_coverage.R (9)

**R07-01** (block M8.1): Neighbours per county (the Census adjacency file, 50 states + DC)  
*Look for:* rows: every county of the 50 states + DC as a time series has them (Alaska folded), less the counties of R07-09, split by rural24; median about 5-6 neighbours (L3-AD-02 keeps the mean between 4 and 8); minimum 1; the max believable for a real county (look the largest up on a map)

**R07-02** (block M8.3): Rural counties at <last quarter>: in the county (mix_in_county) vs in or next to it (mix_nearby)  
*Look for:* moving from 'in the county' to 'in or next to it' only ever adds coverage: no county goes from 'both' to anything else; most 'bank only' counties become 'both' once neighbours count

**R07-03** (block M8.3): Rural counties at <last quarter>: how far you go for a credit union (reach_cu) and for a bank (reach_bank)  
*Look for:* far more rural counties reach a credit union only next door (or not at all) than a bank; 'none nearby' rare for banks; the counts add up to the 1,555 rural counties of the series (the 1,556 with Alaska's Chugach and Copper River counted once, as Valdez-Cordova; Connecticut has none)

**R07-04** (block M8.3): Rural counties at <last quarter>: an office in the county vs one within 10 miles of most residents  
*Look for:* the two definitions mostly agree, but not always: some counties with an office still leave most residents over 10 miles away (large counties), and some without one are covered from next door

**R07-05** (block M8.4): THE ANSWER BOOK -- rural COUNTIES at <last quarter> (distance definitions: more than half the residents)  
*Look for:* in each definition: 'missing at least one' = 'no credit union' + 'no bank' - 'no depository'; 'credit union only' + 'bank only' + 'both' + 'no depository' = every rural county with a value; 'in or next to' never shows more gaps than 'in the county'; definitions 3 and 4 equal for rural counties (all have the 10-mile Fed distance)

**R07-06** (block M8.4): THE ANSWER BOOK -- rural RESIDENTS (millions) at <last quarter>  
*Look for:* the categories of each definition add up the same way as the counties; residents with no credit union within 10 miles near the share of R06-04; rural residents in total about 26 million (2020 Census, v1: 26.1)

**R07-07** (block M8.4): Rural counties with NO credit union, by definition, every period  
*Look for:* a slow rise over time as rural offices close; no period that jumps; 'in or next to the county' far below 'in the county'; this table counts offices of every size, so at 2026Q1 it is at or below v1's $1m+ numbers (760 rural counties with no office, 65 with none next door either; R07-08 compares like with like)

**R07-08** (block M8.6): Rural counties with no office of their own at 2026Q1 ($1m+ credit unions), and whether one is next door  
*Look for:* v1 (RQ9): 760 rural counties with no office; 695 with one next door; 65 with none nearby

**R07-09** (block M8.7): Counties with no neighbour in the adjacency file  
*Look for:* only counties cut off by water, if any (Hawaii's islands; an Alaska borough reached only by sea, and the like): the Census file pairs some island counties across water, so the list can be short or empty; never a mainland county -- DC or a mainland county here means the adjacency file is wrong or cut short

## 08_census.R (7)

**R08-01** (block M9.1): The registry: the 37 ACS fields this build adds to the county table  
*Look for:* one line per field you expect (37 on 14 December 2026: Version 2.0 added the tribal and veteran rows); every name starts acs_; scale 100 exactly for the names ending _pct, and those are ratios; scale 1 for counts, dollars, years and the Gini index; every line the same 5-year ACS year (2024 = the 2020-2024 survey)

**R08-02** (block M9.2): Where each ACS field came from, and how many counties got a value  
*Look for:* every field from the same source (all 'Census API' or all 'data.census.gov CSV'); counties_with_value: 3,145 for a ratio (the 3,144 counties of the 50 states + DC and the folded Alaska row 02261) and 3,144 for a count, a median or the Gini (02261 gets no median or count), plus Puerto Rico's 78 municipios when the source carries them (the API does; a CSV saved for the United States may not); a few lower where the Census suppresses a tiny county's median; a line far below the others means a wrong cell or table

**R08-03** (block M9.4): Share of the 50 states + DC counties with a value, every ACS field (%)  
*Look for:* 100 on almost every line; a median a little below 100 is a suppressed tiny county (R08-07 lists them); anything under 99 WARNs (L3-CE-01)

**R08-04** (block M9.4): Counties where the ACS population and the 2024 population estimate are 10% or more apart  
*Look for:* a short list of small or fast-changing counties (an oil or gas boom, a disaster, a new prison or college); no large county; the national totals it prints (ACS vs the 2024 estimate) -- the ACS a little lower, because the 5-year survey is the average of 2020-2024

**R08-05** (block M9.5): Every ACS field over the counties of the 50 states + DC (numbers_summary)  
*Look for:* rows = the counties of the 50 states + DC on every line; negative = 0 everywhere (the ACS missing codes became empty); the _pct fields between 0 and 100; median age mostly in the 30s to 50s; acs_gini between about 0.3 and 0.7; the population total close to the 2024 estimate (R08-04); empty = the counts of R08-07

**R08-06** (block M9.5): Median of each ACS field: rural counties vs other counties (50 states + DC)  
*Look for:* rural counties should show: smaller population and fewer housing units; OLDER (median age, 65+ higher; 18-34 lower); LOWER broadband, computers, income, home value, rent, bachelor's degrees, work from home; HIGHER no-internet, poverty, SNAP, disability, no high-school diploma, mobile homes, vacant units, owner-occupied, agriculture and mining jobs. A field that goes the other way deserves a look at its cells

**R08-07** (block M9.5): Counties of the 50 states + DC with NO value, field by field  
*Look for:* only very small counties (for example Kalawao HI, Loving TX, a few Alaska boroughs), mostly in the medians; no county with more than a few thousand residents; if a large county is listed, the wrong file or a renamed cell was read

## 09_exits.R (7)

**R09-01** (block M12.1): Outcome codes on the last report of every exit: what exit_codes.csv says each means, and how many exits carry it  
*Look for:* MC on about 80% of exits (RQ16, rural since 2000: MC 452, LC 20, EC 12, AC 6, SC 5 ...); every code with a meaning and a group; label_in_panel empty for the letter codes (the panel has no labels for them, which is why confirmed is FALSE); a line 'not in exit_codes.csv' needs a row there; 'no code' for exits whose last report carries none (few). CONFIRM the meanings against the OCE codebook or the Stata do-file that builds outcome, then set confirmed to TRUE in exit_codes.csv

**R09-02** (block M12.1): Reason codes on the last report of every exit, with their labels from the panel  
*Look for:* labels from the panel's Stata value labels (RQ16: 1 lack of sponsor support, 2 loss or declining field of membership, 3 poor management, 4 poor financial condition, 5 lack of growth, 6 inability to obtain officials, 7 expanded services, 8-16 conversion, merger or purchase and assumption with another institution, corporate restructuring); 7 (expanded services) the most common, then 4; a code with no label means the panel lacks it -- ask OCE

**R09-03** (block M12.2): From cu's exits to cu_exits, 2000Q2 to <last quarter>  
*Look for:* the first line minus the next two equals the fourth (L4-EX-01); conversions about 15 a year (R03-16); renumberings a handful; privately insured a few (mostly in the 2000s, in the states with private share insurance); RQ16 counted 534 rural credit unions that stopped operating since 2000, territories left out -- this table's rural line includes the territories

**R09-04** (block M12.5): Endings by period: rural (rural_last = 1) and not, with the share where members kept an office in the county  
*Look for:* mergers dominate in every period (RQ16, rural since 2000: 93% merged, 7% closed; with the codes read as in exit_codes.csv healthy 35%, distressed 57%, closed 7%); closed exits few and tiny; 'other or not recorded' few; service measured only from 2011 (the branch files); where measured, the county usually still has an office a year later

**R09-05** (block M12.5): Who they were: median size and condition in the last year, by ending (rural exits)  
*Look for:* RQ16 (rural, since 2000): healthy mergers about $3.0m of assets and 740 members, distressed $2.1m and 630, closed $0.7m and 340; distressed mergers with negative ROA in the last year (that is part of the definition); net worth of healthy mergers 7% or more

**R09-06** (block M12.6): Difficulty episodes by the year they began: rural (1) and not (0), and how many began with losses or low capital  
*Look for:* episodes every year from 2001, more around 2008-2011 and 2020; most begin with losses rather than low capital (RQ16: 88% of rural first episodes began with losses, 7% with net worth under 6%); 2001 inflated a little by episodes already running in 2000 (already_running_at_start)

**R09-07** (block M12.6): Where rural first episodes stood three and five years after they began (states + DC, conversions out: the number of episodes it prints)  
*Look for:* RQ16 (8 Dec 2026, rural first episodes 2001 on, 506): three years after 48% recovered, 22% exited, 30% still struggling; five years after 42% / 31% / 27% -- close to those (the RQ16 script found conversions with its own rule; this build uses 03's); episodes too recent to judge are left out of each line

## 10_local_economy.R (6)

**R10-05** (block M11.4): BEA's combined areas, and the county each name was matched to  
*Look for:* about 23 Virginia combinations (an independent city with its county: 'Albemarle + Charlottesville', 'Augusta, Staunton + Waynesboro', ...) and Maui + Kalawao in Hawaii; every piece matched to a county (no empty fips); the first piece a county, the others cities

**R10-01** (block M11.7): The local-economy sources: what each gave  
*Look for:* Census population 2000 to the last estimate year (about 3,140 places); LAUS, QCEW, BEA, SAIPE and FHFA each from 2000 (or their first year) to their latest release -- a source missing here gave empty columns (its L1-LE line WARNs); about 3,140-3,220 counties each (Puerto Rico in LAUS and QCEW)

**R10-02** (block M11.7): National totals by year from county_year (50 states + DC)  
*Look for:* population 282.2m (2000), 309.3m (2010), 331.5m (2020), about 340m (2024); unemployment 4.0% (2000), 9.6% (2010), 3.7% (2019), 8.1% (2020), about 4.0% (2024); QCEW jobs about 130m (2000) and 157m (2024); personal income about $8,600bn (2000) and $24,000bn+ (2024); the county median poverty rate around 12-17%; house prices up most years, down 2008-2011; 0 where a source is missing

**R10-03** (block M11.7): The local economy in 2024 (the latest year every source covers): rural counties vs other (numbers_summary over counties, 50 states + DC)  
*Look for:* rural counties: higher unemployment and poverty, lower income per head, wage and median household income, population growth near zero or negative in many, a larger farm income share (negative in a few: farm losses), house prices rising less; no impossible value

**R10-06** (block M11.7): Places in county_year that match no county of today's county table  
*Look for:* only: Connecticut's eight old counties (09001-09015) up to the year each source moved to the planning regions; the Alaska areas split in 2007-2008 (02232, 02280, 02201) in the years a source still reports them; a source's statewide 'unknown county' if it has one -- nothing else

**R10-04** (block M11.8): Headquarters county vs office-weighted local economy, rural credit unions, 2024 (numbers_summary)  
*Look for:* office-weighted values close to the headquarters values for most rural credit unions (most have all their offices in one or two counties: counties_with_offices median 1); the largest differences for credit unions with offices in a metro area; ow_* empty only where the credit union has no placed office that quarter

## 11_membership.R (6)

**R11-01** (block M13.1): Tract residents, adults, tribal (AIAN) and veteran residents: rural (1) and not (0), 50 states + DC  
*Look for:* 2020 Census, all tracts: 331.4 million residents, 258.3 million adults, 3.73 million American Indian and Alaska Native alone (1.1%); ACS 2020-2024: about 17-18 million veterans (about 6.5-7% of civilian adults); rural tracts: a higher AIAN share (tribal lands are mostly rural) and a higher veteran share

**R11-02** (block M13.1): Tribal (AIAN) and veteran residents more than 10 miles from a credit union office or any depository, <last quarter>  
*Look for:* rural AIAN residents far more often beyond 10 miles from a credit union office than rural residents as a whole (tribal lands are remote); veterans about like all residents; beyond 10 miles from ANY depository always the smaller share; these are the numbers RQ8/RQ9 quote for tribal access

**R11-03** (block M13.2): Plausibility of members and potential members, by year (credit unions at their last report of the year)  
*Look for:* potential members missing for a few percent; median penetration about 0.1-0.25 and fairly steady; penetration above 1 for a small number of credit unions a year (a field drawn narrowly, or a typing slip -- look at the largest); members per office median a few thousand (from 2010; empty before); above 20,000 only for a handful of large credit unions with few offices (online-heavy)

**R11-04** (block M13.2): Penetration and members per office by charter type, field type and rural flag, 2026 (median; credit unions with a valid potential)  
*Look for:* the within-charter-type comparison the study asked for: occupational (SEG) charters with the highest penetration (a small, defined field); community charters with fields of hundreds of thousands and low penetration; state charters (TOM 99, type 2) not coded by NCUA; rural credit unions with smaller fields and, within a field type, higher penetration

**R11-05** (block M13.3): Constructed vs reported potential members, <last quarter> by field type and rural flag  
*Look for:* community charters: a clear positive correlation of the logs (reported fields are drawn around the same places the offices serve), reported over constructed often above 1 (a community field covers whole counties, beyond the Fed distance); occupational (SEG) charters: a weak correlation -- their field is a set of employers, not a place (the reason they are flagged); members per reach adult higher for rural credit unions

**R11-06** (block M13.4): Members per resident by county, 2024: headquarters-based vs spread over offices (numbers_summary)  
*Look for:* spread over offices: a median of about 0.2-0.4 members per resident (about 140 million members for 340 million people); headquarters-based: many counties at 0 and a few above 1 (a large credit union's members all counted at its headquarters) -- the reason the office-weighted measure exists; rural counties lower on both

## 12_reconcile.R (6)

**R12-01** (block M4.2): Do the tables agree with one another? <last quarter> (Connecticut's old counties allowed)  
*Look for:* every count 0; the two percentages above their 'want' (the checks L4-XT-01 to 07, 16-17 and 20 test the same lines)

**R12-02** (block M4.2): Credit unions whose headquarters county differs between the Call Report and the branch file, <last quarter> (outside Connecticut)  
*Look for:* a short list (L4-XT-07 wants agreement above 97%): a move between counties, an address on a county line, or a county coded differently. Lines with rural_flag_differs TRUE come first and matter most: the Call Report county decides 'rural' (03_callreport.R), so look up those credit unions' headquarters addresses by hand. Connecticut is left out: its Call Report county can be an old county while the branch file has the 2022 planning region, and Connecticut is never rural

**R12-03** (block M4.3): Entrants after the branch files begin: entry type vs offices BEFORE the first Call Report  
*Look for:* FALSE for start-ups, charter conversions and renumbered credit unions (a new charter number has no earlier offices); TRUE is expected for insurance conversions (as privately insured credit unions, type 3, they were already in the branch files before they entered cr); R12-04 lists any start-up with earlier offices, which should be none

**R12-04** (block M4.3): Start-ups that had offices before their first Call Report (want none)  
*Look for:* no rows. A row is a 'start-up' that may really be a conversion or a renumbering: check its name and offices in the branch files and its first Call Report

**R12-05** (block M4.4): THE ANCHORS: every number the report may quote, with v1 where v1 measured the same thing  
*Look for:* agrees = yes on every line with a v1 value (at 2026Q1: 4,250 credit unions; 474 rural = 467 states + 7 territories = 463 with $1m+ and 11 under; 1,556 rural counties; 169 changed status); the first and last quarters right; the coverage lines (no office, mostly over 10 miles, residents beyond 10 miles) count offices of every size, so at or below v1's $1m+ numbers (760, 885, 11.68m; R07-08 compares like with like); rural credit unions about 11% of all; every 'subset' line no bigger than the line it is a subset of (R12-06); Version 2.0 lines: panel_first_year 2000; rural_stopped_operating near RQ16's 534 (since 2000, conversions out), about 90% merged; rural difficulty episodes near RQ16's 506, about half recovered three years on; rural AIAN residents beyond 10 miles well above the rural average

**R12-06** (block M4.5): Identities among the anchors  
*Look for:* holds = TRUE on every line (the checks L4-XT-08 to 12, 18 and 19 test the same lines: a FALSE is also a FAIL, and 09 will not save)

## 13_freeze.R (3)

**R13-01** (block M5.1): Checks of the build, script by script (PASS / WARN / FAIL)  
*Look for:* every script 01-12 listed; FAIL 0 everywhere (or the column is absent); a script with far fewer checks than in the last build (TEST_REPORT.md has the counts) did not run in full

**R13-02** (block M5.1): Every WARN of the build (a finding to read, not an error)  
*Look for:* read every line: each WARN is either explained (a known difference from v1, an optional file not supplied, a finding for the report) or a problem to fix before this build is used; write the explanation in confirm("R13-02", note = "...")

**R13-03** (block M5.3): Columns that are entirely empty in the final tables  
*Look for:* only optional fields the source does not carry: the OCE panel's optional columns that are not in this panel (R03-01 shows which), the AgLending columns if that file was not supplied, fields a file version lacks; a core column here (assets, members, fips, rural24, a coverage column) means a read or a join failed

## 14_diff.R (2)

**R14-01** (block M10.2): Differences OUTSIDE tolerance: <this build> vs <the published build>  
*Look for:* none. Each line here stops publication until someone explains it: a column dropped, renamed or retyped on purpose, an anchor or a table lost, or a number that moved beyond its tolerance for a known reason (a corrected input, a changed definition). Write the reason in confirm("R14-01", note = "...") before setting PUBLISH_DESPITE_DRIFT <- TRUE

**R14-02** (block M10.2): What moved WITHIN tolerance, and what is new (anchors, tables, columns)  
*Look for* (it prints the line that fits the build): the same quarter rebuilt: nothing should move, so this should say 'nothing moved, nothing new' -- unless this version of the code added an anchor, a table or a column on purpose; any other line is a change in the code or the inputs: find which. A new quarter: the quarter markers move; small moves in the expected direction (fewer credit unions, more rows in the quarterly tables, a few counties changing coverage); nothing that moves against the trend without a reason; new anchors, tables or columns only if this version of the code added them. A first build: there is nothing to compare with, so this says 'nothing moved, nothing new'
