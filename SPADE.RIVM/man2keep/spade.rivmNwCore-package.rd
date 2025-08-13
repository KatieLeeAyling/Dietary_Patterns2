\name{SPADE.RIVM-package}
\alias{spade.RIVM-package}
\alias{SPADE.RIVM}
\docType{package}
\title{
\pkg{SPADE.RIVM} : SPADE, a Statistical Program to Assess Dietary Exposure 
}
\description{
SPADE is developped at the RIVM (National Institute for Public Health and the
 Environment of the Netherlands) and contains various programs for estimating the 
 habitual (usual) intake distribution of micronutrients, foods,  
 supplements and combinations of these compounds. \cr
 The R package SPADE.RIVM together with a detailed tutorial/manual is available 
 at \code{www.spade.nl}\cr\cr

SPADE is intended for the estimation of habitual intake distributions of\cr
1.	\bold{daily intakes} of e.g. micronutrients (1-part model)\cr
2.	\bold{episodical intakes} of e.g. foods, where all persons are supposed to be 
potential consumers of the food (2-part model)\cr
3.	\bold{intakes of dietary supplements} (daily or episodical)\cr
Supplements have often a non-continuous density but a spicky one. A 
special model, developed by the SPADE team, is used. Information on the 
frequency of the dietary supplements can be taken into account.\cr
4.	\bold{episodical intakes, containing zeros from real never-consumers} \cr
External information on real never-consumers is needed, 
e.g. information from a Food Frequency Questionnaire (FFQ), 
which indicates the zeros of the real never-consumers of e.g. the food.\cr
5.	\bold{intakes from one food source and one dietary supplement} (3-part model)\cr 
where external information is available on the users and non-users of the 
supplement. For this case the first-shrink-then-add approach is implemented and 
also the user and non-user parts of the sample are modelled separately.\cr
6.	\bold{intakes of micronutrients from several food sources, one fortified food with
 known non-consumers, and one supplement} (multi-part model) \cr
 Also here the first-shrink-then-add approach is used, but in contrast with 
 5., the supplement user part and non-user part of the supplements are modelled 
 at once.\cr
7.	\bold{intakes from daily or episodical intakes for various subgroups} (1- and 2-part model)\cr 
	 The function divides the original data into the user-defined subgroups,
	 (e.g. social economic status (SES), gender or region) and carries out for the
	 whole sample and for each subgroup the 1- or 2-part model. \cr\cr

\bold{Options in SPADE}\cr
SPADE is still in development, but many options are already available. \cr
We mention the most important ones.\cr
\tabular{ll}{
 \tab	SPADE models the intakes after a Box-Cox transformation as a continuous 
function of age, in years or another time unit. The intake amounts are modelled with a fractional polynomial of age
and in case of episodical intakes also a second model part is needed 
in which the intake frequencies are modelled with a Beta-Binomial distribution 
and again as a function of age. For more flexibility, cubic splines are used. 
Several (fast) approaches for the back-transformation are implemented.\cr
 \tab	The resulting usual intake distributions are reported in tables and 
graphically in plots for every age unit and also diagnostic reports and 
graphics are provided.\cr
 \tab The user can define easily age classes and the final results are reported 
per age class in tables and graphically in plots. \cr
 \tab	Survey weights (including sampling strata) are allowed and handled in all 
models.\cr 
 \tab	Comparison with dietary reference values. The estimated usual intake 
distributions can be simultaneously compared with the user provided 
dietary reference values: allowed are 2 lower cut-off point, 
2 upper cut-off point and one Adequate Intake (AI).\cr
 \tab	The uncertainty in the final results (percentiles per age or age-class,
 proportions below or above the cut-off points) are provided as confidence 
 intervals obtained by dedicated bootstrap functions, 
 which provide also several diagnostic plots.\cr
 \tab	Diagnostic and reporting graphics are saved automatically in one of the 
following formats: jpeg, wmf or jpg in colour or gray-scale plots.\cr
 \tab	Final tables are saved as csv-files which can be used easily in 
Excel or ASCII editors.\cr
 \tab	A detailed user-manual/tutorial is available at \code{www.spade.nl}.
\cr\cr
}
\bold{Advantages of SPADE}\cr
\tabular{ll}{
- \tab the latest version of SPADE is always available at \code{www.spade.nl}\cr
- \tab easily to install in the free available statistical program R\cr
- \tab detailed manual-tutorial available\cr
- \tab SPADE is not web-based, so no need to upload data to an external website\cr
- \tab open source, changes and extensions are possible \cr
   \tab the SPADE team appreciates the communications of these changes to
   add them, if useful, to SPADE. \cr
}
}
\details{
\tabular{ll}{
Package: \tab SPADE.RIVM\cr
Type: \tab Package\cr
LazyLoad: \tab no\cr
}
~~ An overview of how to use the package, including the most ~~
~~ important functions ~~
}

\author{
%%  ~~who you are~~
Arnold Dekkers PhD\cr
Janneke Verkaik-Kloosterman PhD\cr
Marga Ocke' PhD\cr
National Institute of Public Health and the Environment (RIVM)\cr
Bilthoven, the Netherlands\cr
email: spade@rivm.nl (the SPADE TEAM)\cr

Maintainer: Arnold Dekkers <Arnold.Dekkers@rivm.nl>
}
\references{
  Dekkers, Arnold LM, Verkaik-Kloosterman, Janneke, van Rossum,
  Caroline T.M., Ocke, Marga C.\cr
  SPADE, a new statistical program to estimate habitual dietary intake
  from multiple food sources and dietary supplements\cr
  J. Nutr., 2014, 144 (12), to appear, \cr
  http://dx.doi.org/10.3945/jn.114.191288\cr\cr

  Arnold Dekkers, Janneke Verkaik-Kloosterman, Caroline van Rossum,
  Marga Ocke\cr
  SPADE, Statistical Program to Assess habitual Dietary Exposure\cr
  Manual 2.1\cr
  March 2016, RIVM, Bilthoven, The Netherlands\cr
  freely available at \code{www.spade.nl}\cr
}

\keyword{ package }
\seealso{
~~ Optional links to other man pages, e.g. ~~
~~ \code{\link[<pkg>:<pkg>-package]{<pkg>}} ~~
}
\examples{
1-part model for daily intakes
 \code{f.spade(frml.ia=folate~fp(age,frml.if="no.if",data=DNFCS,min.age=7,
 max.age=69,sex="male")
 }

2-part model for episodically consumed foods
set first the random seed to get identical results
 \code{set.seed(10)
 f.spade(frml.ia=syn_fol~fp(age,frml.if=syn_fol~cs(age),data=DNFCS,
 min.age=7,max.age=69,sex="male")
 }

2-part model for intakes from dietary supplements
 \code{set.seed(20140325)
 f.spade.supplement(frml.ia=s_syn_fol~age, frml.if=s_syn_fol~cs(age), 
  supp.user.name = "user", data=DNFCS, min.age=7, max.age = 69, sex.label ="female", 
  dt.pop = population2008, age.classes = c(6,9,13,19,30,50,69))
 }

2-part with known never-aclohol users
 \code{set.seed(20140424)
 f.spade.neverconsumers(frml.ia=alcohol~fp(age),
  frml.if=alcohol~cs(age), data=DNFCS, min.age=18, max.age=69,sex="female", 
  prb=c(seq(0.25,by=0.05,to=0.50),.90,.95,.99), dgts.distr=1, 
  age.classes=c(17,19,30,50,69), dt.pop=population2008, 
  neveruser.name="user_alcohol",neveruser.index=0)
  }

3-part model for intakes from one food source and one dietary supplement
 \code{set.seed(20140325)
 f.spade3 (
  frml.ia.nonsu = syn_fol ~ fp(age), 
  frml.if.nonsu = syn_fol ~ cs(age),
  frml.ia.su = syn_fol ~ fp(age), 
  frml.if.su = syn_fol ~ cs(age), 
  frml.ia.supp = s_syn_fol ~ age + vitb_freq_win + fol_freq_win +
    mult_freq_win + multmin_freq_win + vitb_freq_rest + 
    fol_freq_rest + mult_freq_rest,
  frml.if.supp = s_syn_fol ~ cs(age),  
  supp.user.name = "user", 
  data = DNFCS, 
  min.age = 7, 
  max.age = 69, 
  sex.label = "female", 
  age.classes = c(6,13,30,69), 
  weights.name = "w_demoseas_comb_nas",
  dt.pop = population2008)
}
}
