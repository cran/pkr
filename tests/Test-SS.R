require(pkr)

# Steady-state pass-through (NonCompart >= 0.8.5): SS, tau and unitTau must reach the
# engine unchanged, the returnNA=TRUE padding must keep AUCTAU and CAVG at the end of the
# fixed 50-parameter vector, the report must state the dosing interval, and the argument
# checks must reach the caller before any file is opened.

Fail = function(msg) stop(paste("Test Failed!", msg))
x = c(0, 1, 2, 4, 8, 12); y = c(2, 6, 10, 8, 4, 2)   # q12h at steady state, AUCtau = 66

## 1. sNCA is a faithful wrapper ---------------------------------------------------------
r = sNCA(x, y, dose=100, concUnit="mg/L", SS=TRUE, tau=12, returnNA=FALSE)
r0 = NonCompart::sNCA(x, y, dose=100, concUnit="mg/L", SS=TRUE, tau=12, R2ADJ=0)
if (!isTRUE(all.equal(r, r0, check.attributes=FALSE))) Fail("sNCA(SS=TRUE) must equal NonCompart::sNCA")
if (r["AUCTAU"] != 66 || r["CAVG"] != 5.5) Fail("AUCTAU/CAVG")
if (!isTRUE(all.equal(unname(r["CLFO"]), 100/66))) Fail("CLFO must be dose/AUCTAU")
rd = sNCA(x, y, dose=100, concUnit="mg/L", SS=TRUE, tau=0.5, unitTau="d", returnNA=FALSE)
if (!isTRUE(all.equal(rd, r))) Fail("tau in days must give the same result")

## 2. returnNA=TRUE padding ----------------------------------------------------------------
rp = sNCA(x, y, dose=100, concUnit="mg/L", SS=TRUE, tau=12)
if (length(rp) != 50) Fail("returnNA=TRUE must give the fixed 50-parameter vector")
if (!identical(names(rp)[c(1, 2, 48)], c("b0", "CMAX", "VSSP"))) Fail("the first 48 positions must be unchanged")
if (!identical(tail(names(rp), 2), c("AUCTAU", "CAVG"))) Fail("AUCTAU and CAVG must be the last two positions")
if (rp["AUCTAU"] != 66 || rp["CAVG"] != 5.5) Fail("padded AUCTAU/CAVG")
if (length(attr(rp, "units")) != 50) Fail("units attribute of the padded vector")
if (attr(rp, "units")[49] != "h*mg/L" || attr(rp, "units")[50] != "mg/L") Fail("units of AUCTAU and CAVG")
rq = sNCA(x, y, dose=100, concUnit="mg/L")
if (length(rq) != 50 || !all(is.na(rq[c("AUCTAU", "CAVG")]))) Fail("without SS the two positions are NA")

## 3. tblNCA passes SS, tau and unitTau through, per subject -------------------------------
d = rbind(data.frame(ID="A", Time=x, conc=y), data.frame(ID="B", Time=x, conc=2*y))
t1 = tblNCA(d, key="ID", dose=100, concUnit="mg/L", SS=TRUE, tau=c(12, 10))
t0 = NonCompart::tblNCA(d, key="ID", dose=100, concUnit="mg/L", SS=TRUE, tau=c(12, 10))
if (!isTRUE(all.equal(t1$AUCTAU, t0$AUCTAU)) || !isTRUE(all.equal(t1$CLFO, t0$CLFO))) Fail("tblNCA pass-through")
if (!isTRUE(all.equal(t1$AUCTAU, c(66, 122)))) Fail("tblNCA per-subject tau")
if (any(c("CLFP", "VZFP") %in% colnames(t1))) Fail("returnNA=FALSE drops the all-NA steady-state columns")

## 4. Argument checks reach the caller before any file is written --------------------------
e = tryCatch(sNCA(x, y, dose=100, SS=TRUE), error=function(e) conditionMessage(e))
if (!is.character(e) || !grepl("requires tau", e)) Fail("SS=TRUE without tau must stop")
f0 = file.path(tempdir(), "pkr-ss-no-tau.pdf")
e = tryCatch(pdfNCA(f0, d, colSubj="ID", dose=100, SS=TRUE), error=function(e) conditionMessage(e))
if (!is.character(e) || !grepl("requires tau", e)) Fail("pdfNCA SS=TRUE without tau must stop")
if (file.exists(f0)) Fail("pdfNCA must stop before opening the file")

## 5. The text report states the dosing interval and carries the new lines ----------------
txt = txtNCA(x, y, dose=100, concUnit="mg/L", SS=TRUE, tau=12)
if (!any(grepl("^Steady State: Yes \\(dosing interval tau = 12 h", txt))) Fail("txtNCA must state the dosing interval")
if (!any(grepl("^AUCTAU +AUC Over Dosing Interval +66\\.0000", txt))) Fail("txtNCA AUCTAU line")
if (!any(grepl("^CAVG +Average Concentration +5\\.5000", txt))) Fail("txtNCA CAVG line")
if (any(grepl("^CLFP |^VZFP ", txt))) Fail("NA parameters must not be printed")
txt0 = txtNCA(x, y, dose=100, concUnit="mg/L")
if (any(grepl("Steady State|^AUCTAU |^CAVG ", txt0))) Fail("SS=FALSE must not add steady-state lines")
f = file.path(tempdir(), "pkr-ss.pdf")
pdfNCA(f, d, colSubj="ID", dose=100, concUnit="mg/L", SS=TRUE, tau=12)
if (!file.exists(f) || file.info(f)$size < 1000) Fail("pdfNCA with SS=TRUE did not write a pdf")
unlink(f)

## 6. conv.pp treats the new columns as numeric --------------------------------------------
pp = conv.pp(cbind(SUBJID=c("A", "B"), AUCTAU=c("66", "132"), CAVG=c("5.5", "11")))
if (!is.numeric(pp$AUCTAU) || !is.numeric(pp$CAVG)) Fail("conv.pp must treat AUCTAU and CAVG as numeric")

## 7. Steady-state MRT and Vss of NonCompart 0.8.5 reach the result ------------------------
# MRT to infinity at steady state is (AUMCtau + tau*(AUCinf - AUCtau))/AUCtau. On the fixture
# AUMCtau is the hand sum 3+13+52+128+112 = 308 and AUCinf - AUCtau is Clast/lz = 2/lz.
lz = log(2)/4
if (!isTRUE(all.equal(unname(r["MRTEVIFO"]), (308 + 12*2/lz)/66))) Fail("MRTEVIFO at steady state")
if (!isTRUE(all.equal(unname(rp["MRTEVIFO"]), (308 + 12*2/lz)/66))) Fail("padded MRTEVIFO at steady state")
# A one-compartment bolus at steady state, dose 100 every 12 h, V = 20, half-life 4 h. With
# down="Log" every area is exact, so MRT must be 1/k and Vss must be V.
tt = seq(0, 12, 2)
rb = sNCA(tt, 100/20*exp(-lz*tt)/(1 - exp(-lz*12)), dose=100, adm="Bolus", concUnit="mg/L", down="Log", SS=TRUE, tau=12)
if (!isTRUE(all.equal(unname(rb["MRTIVIFO"]), 1/lz))) Fail("bolus MRTIVIFO at steady state")
if (!isTRUE(all.equal(unname(rb[c("VSSO", "VSSP")]), c(20, 20)))) Fail("bolus VSSO and VSSP at steady state")
# Cmax and Tmax come from within the dosing interval.
rc = sNCA(c(x, 16), c(y, 20), dose=100, concUnit="mg/L", SS=TRUE, tau=12)
if (rc["CMAX"] != 10 || rc["TMAX"] != 2) Fail("CMAX and TMAX within the dosing interval")

cat("Test-SS.R (pkr): all steady-state pass-through checks passed\n")
