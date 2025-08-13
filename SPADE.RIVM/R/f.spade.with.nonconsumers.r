#' depricated function
#' @export
f.spade.with.nonconsumers <- function (frml.ia, frml.if, neveruser.name, 
	neveruser.index, data, min.age, max.age, sex.label, weights.name = NULL, 
	dt.pop = NULL,	lambda = NULL, backtrans.nr = 2, n.ppa = 100, seed = NULL, 
	age.classes = NULL, 	prb = c(5, 10, 25, 50, 75, 90, 95)/100,	
	EAR.names = NULL, AI.names = NULL, 
	UL.names = NULL, dgts = 3, dgts.distr = 0, dgts.dri = 1, R.ok = FALSE,	
	verbose = TRUE, plot.dev = 4, colours.ok = TRUE, 
	spade.output.path = NULL, output.name = NULL,
	fun.name = "spade.neverconsumers", subgroups.ok = FALSE, outlier.ok = FALSE,
	automatic.ok = TRUE, bootstrap.ok = FALSE,  STOP_bpVAR = 1E-4,
	eps.prob = 0.0001,	eps.norm = 0.0001, correct.neverusers = 0,
	csv.output.path = NULL, ia.method = NULL)
{
	message("Please use f.spade.neverconsumers instead of this function")
	message(paste0("Easy to do: replace in your script \n",
  "f.spade.with.nonconsumers by f.spade.neverconsumers"))

}

