\name{tblNCA}
\alias{tblNCA}
\title{Table output NCA}
\description{do multiple NCA and returns a result table.}
\usage{
tblNCA(concData, key = "Subject", colTime = "Time", colConc = "conc", dose = 0,
       adm = "Extravascular", dur = 0, doseUnit = "mg", timeUnit = "h",
       concUnit = "ug/L", down = "Linear", MW = 0, returnNA = FALSE,
       SS = FALSE, tau = NA, unitTau = "h")
}
\arguments{
  \item{concData}{concentration data table}
  \item{key}{column names of concData to be shown at the output table}
  \item{colTime}{column name for time}
  \item{colConc}{column name for concentration}
  \item{dose}{administered dose}
  \item{adm}{one of \code{"Bolus"} or \code{"Infusion"} or \code{"Extravascular"} to indicate drug administration mode}
  \item{dur}{duration of infusion}
  \item{doseUnit}{unit of dose}
  \item{timeUnit}{unit of time}
  \item{concUnit}{unit of concentration}
  \item{down}{method to calculate AUC, \code{"Linear"} or \code{"Log"}}
  \item{MW}{molecular weight of drug}
  \item{returnNA}{if \code{returnNA} is \code{TRUE}, it returns NA values also.}
  \item{SS}{if steady-state, this should be TRUE and \code{tau} must be given. AUCTAU (AUC over one dosing interval, 0 to tau) is then used instead of AUCIFO for the calculation of Vz (VZFO, VZO) and CL (CLFO, CLO), CMAX and TMAX are taken from the samples within the dosing interval, the MRT to infinity is (AUMC from 0 to tau + tau * (AUCinf - AUCTAU)) / AUCTAU, Vdss (VSSO, VSSP) is that MRT times CLO, and the columns AUCTAU and CAVG are added. Passed through to \code{\link[NonCompart]{tblNCA}}.}
  \item{tau}{dosing interval in the unit of \code{unitTau}, a positive scalar or one value per NCA (subject). Required when \code{SS = TRUE}; ignored, with a warning, otherwise.}
  \item{unitTau}{unit of \code{tau}: \code{"h"} (default), \code{"min"}, \code{"s"}, \code{"d"}, \code{"wk"} or their common spellings. \code{tau} is converted into \code{timeUnit} before use.}
}
\value{Basically same with \code{\link{sNCA}}}
\author{Kyun-Seop Bae <k@acr.kr>}
\seealso{
\code{\link{help}}, \code{\link{sNCA}}
}
\examples{
tblNCA(Theoph, key="Subject", dose=320, concUnit="mg/L")
tblNCA(Indometh, key="Subject", colTime="time", colConc="conc", dose=25, 
       adm="Infusion", dur=0.5, concUnit="mg/L")
}
\keyword{Output Form}
