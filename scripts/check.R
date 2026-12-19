# Compare at the precision reported in the manuscript.
stopifnot(
 all(one$Stars=="***"),
 all(round(filter(one,Media=="Total")$Mean,3)==c(.219,.308)),
 all(two$N==c(86,86,77)),
 all(round(two$Difference,4)==c(.0013,-.0033,-.0047)),
 all(round(two$CI_Lower,4)==c(-.0046,-.0136,-.0214)),
 all(round(two$CI_Upper,4)==c(.0072,.0070,.0119)),
 all(round(two$p,3)==c(.659,.524,.572)),
 nrow(inv)==24,sum(inv$Instagram)==1214,sum(inv$YouTube)==3321,
 all(round(filter(a2,Media=="Total")$Mean,2)==c(343.10,1141.95)),
 all(round(filter(a2,Media=="Total")$SD,2)==c(273.96,1370.73)),
 all(round(arrange(a3,Media)$p,3)==c(.830,.063,.809,.252)),
 all(round(f2stats$p,3)==c(.159,.344)),nrow(f3)==24,nrow(w)==77,
 all(file.exists(sprintf("output/png/Figure_%d_journal.png",1:4))))
message("Manuscript checks passed.")
