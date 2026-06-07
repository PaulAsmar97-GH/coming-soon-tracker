# =============================================================================
# PlugShare verification log - single source of truth for the Coming Soon Tracker
# Columns: key (address substring), id (PlugShare location ID or ""),
#          status (PlugShare status), operational (No/Yes/Under Repair/Not found),
#          network, plugs, chargers, power, checkins, notes
# Verified by Abdirashid M. Dahir on 2026-06-05.
# Add a row here as each station is checked; both build scripts read this file.
# =============================================================================
VERIF_DATE <- "2026-06-05"
VERIF_BY   <- "Abdirashid M. Dahir"

.rows <- rbind(
c("7970 S Energy Drive","181552","Under Repair","Under Repair","EV Connect (non-networked)","CCS1, J-1772","6","60-125 kW","85","V2G prototype demo site (BIC); DCFC for internal testing, not regularly public; recent reviews report all ports broken."),
c("16502 IN-63","1090483","Coming Soon","No","Total Energy Solutions (non-networked)","CCS1","1","200 (announced)","0","Still Coming Soon on PlugShare. GOEVIN funded, due 12/31/2026."),
c("2964 W 100 N","","Not found on PlugShare","Not found","","","","","","Not listed on PlugShare as of 2026-06-05 (US-31/US-24, Peru)."),
c("2050 E Blue Lick","1156629","Coming Soon","No","Non-networked","CCS1","1","","","Coming Soon on PlugShare. Permit: install electric charging stations."),
c("904 IN-229","636413","Coming Soon","No","Non-networked","CCS1","2","","","Coming Soon on PlugShare. Gas station."),
c("620 Morton Ave","1090471","Coming Soon","No","Red E Charge","CCS1","1","200 (announced)","1","Future Red E Charge site, GOEVIN funds, due 12/31/2026."),
c("1902 Willow St","1090477","Coming Soon","No","Red E Charge","CCS1","1","200 (announced)","","Future Red E Charge site, GOEVIN funds, due 12/31/2026."),
c("5071 Preston Hwy","","Not found on PlugShare","Not found","","","","","","Not listed on PlugShare as of 2026-06-05."),
c("1354 Veterans Pkwy","658515","Coming Soon","No","Non-networked","NACS (Tesla), CCS1","2","","0","Under construction; up to 8 DC fast chargers planned (Wawa Clarksville)."),
c("1401 Ripley St","568375","Coming Soon","No","Non-networked","CCS1","2","","5","Flying J #650. GOEVIN, due 12/31/2026."),
c("17499 Dixie Highway","738639","Coming Soon","No","EvGateway","CCS1","4","200","","HondoGO DCFC 200 kW EV charging station. Open 24/7."),
c("1771-17825 S. Halsted","807631","Coming Soon","No","EvGateway","CCS1","8","","","HondoGO Homewood. Open 24/7."),
c("1776 S Court St","625361","Coming Soon","No","Non-networked","CCS1","1","","","Road Ranger, Grayville IL."),
c("215 W Day Rd","657329","Coming Soon","No","Non-networked","CCS1","1","","","Hyatt Place South Bend (hotel)."),
c("2560 Garfield","1614127","Coming Soon","No","IONNA","CCS1, NACS (Tesla)","5","","6","IONNA Gary Rechargery Relay: CCS1 x3 + NACS x2. Open 24/7."),
c("3105 S Doyle","568373","Coming Soon","No","Non-networked","CCS1","2","","21","Flying J #304. Rd.1 NEVI Award. Open 24/7."),
c("3423 Broadway","600409","Available (Operational)","Yes","EV Connect","CCS1","1","~45 kW observed","4","LIVE on PlugShare: no Coming Soon label, no Report-as-Available link, user photo of active charge (45 kW). CANDIDATE to flip to Operational in master_Data.csv."),
c("355 N Main St Cloverdale","1090335","Coming Soon","No","Non-networked","CCS1","1","","","Future Francis Energy site, GOEVIN, due 12/31/2026 (Casey's Cloverdale)."),
c("3620 Commerce","1090370","Coming Soon","No","Non-networked","CCS1","1","","","Future Heartland Charging Services site, GOEVIN, due 12/31/2026 (Woodland Plaza)."),
c("3790 South St","1651717","Coming Soon","No","IONNA","CCS1, NACS (Tesla)","8","","","IONNA Lafayette @ Wawa: CCS1 x4 + NACS x4. Open 24/7."),
c("5349 W Pike Plaza","566585","Coming Soon","No","Non-networked","CCS1","2","","1","Meijer Pike Plaza. Long-standing Coming Soon; reviewer asks if scrapped."),
c("5725 Coventry","1090479","Coming Soon","No","Non-networked","NACS (Tesla)","8","325","","Kroger: 8 Superchargers up to 325 kW. GOEVIN. Open 24/7."),
c("5844 Freelandville","1090368","Coming Soon","No","Non-networked","CCS1","1","","","PlugShare lists as Casey's. Future Francis Energy site, GOEVIN (Oaktown)."),
c("6255 State Rd 18","568372","Coming Soon","No","Non-networked","CCS1","2","","18","Flying J #1086. Ultimate Charge 360 Network. Open 24/7."),
c("8300 E 96th St","1595092","Coming Soon","No","Walmart EV Charging","NACS (Tesla), CCS1","2","","2","Walmart #1557 Fishers: construction commenced grocery side; permits filed."),
c("834 Highland St","1623182","Coming Soon","No","Non-networked","CCS1","2","","0","Hammond City Hall (Government). Free parking."),
c("899 E Main St","1090484","Coming Soon","No","Non-networked","CCS1","1","","0","Marathon Greenwood. Village Pantry LLC award, GOEVIN, due 12/31/2026."),
c("939 IL-49","652906","Coming Soon","No","Non-networked","CCS1","4","","0","Phillips 66 Casey IL. Meyer Oil Rd.1 NEVI Award $854,641. Open 24/7."),
c("4607 National Rd","","Not found on PlugShare","Not found","","","","","","Not found on PlugShare as of 2026-06-05 (user-verified; Wetzel CDJR, Richmond IN)."),
c("10619 9A Rd","1090403","Coming Soon","No","Pilot/EVgo (non-networked)","CCS1","1","","1","Pilot #198 Plymouth. Future Pilot/EVgo site, GOEVIN, due 12/31/2026. May 2026: construction nearly complete but not yet powered."),
c("2640 North 600 West","1090404","Available (Operational)","Yes","GM Energy / Pilot Flying J","CCS","6 (4 avail/1 in-use/1 unavail)","350","11","LIVE on PlugShare: CCS 350 kW, actively used (June 2026 sessions 143-303 kW), no Coming Soon label. CANDIDATE to flip to Operational in master_Data.csv."),
c("4403 IN-32","568366","Coming Soon","No","GM Energy (non-networked)","CCS1","2","","5","Pilot #247 Crawfordsville. GM Energy Network. GOEVIN, due 12/31/2026; no construction per 2025 reviews."),
c("6424 Brick Rd","568376","Coming Soon","No","GM Energy (non-networked)","CCS1","2","","6","Pilot #35 South Bend. GM Energy Network. GOEVIN, due 12/31/2026; no visible progress May 2026."),
c("18011 Colorado St","","Not found on PlugShare","Not found","","","","","","Not found on PlugShare as of 2026-06-05 (user-verified; Pilot #448 Hebron)."),
c("5300 South State Rte 3","","Not found on PlugShare","Not found","","","","","","Not found on PlugShare as of 2026-06-05 (user-verified; Pilot Travel Centers, Spiceland).")
)
VERIF <- as.data.frame(.rows, stringsAsFactors = FALSE)
names(VERIF) <- c("key","id","status","operational","network","plugs","chargers","power","checkins","notes")

verif_idx <- function(a) {
  if (is.na(a) || a == "") return(NA_integer_)
  hit <- which(vapply(VERIF$key, function(k) grepl(k, a, fixed = TRUE), logical(1)))
  if (length(hit) == 0) NA_integer_ else hit[1]
}
verif_link <- function(i) if (!is.na(i) && VERIF$id[i] != "")
  paste0("https://www.plugshare.com/location/", VERIF$id[i]) else NA_character_
