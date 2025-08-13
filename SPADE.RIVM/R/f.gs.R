f.gs <-
function (plot.nr) 
{
	if (.Device == "null device" | .Device == "windows")
	windows(4,4,11,
		xpos=-325+as.numeric(plot.nr)*20,
		ypos=(as.numeric(plot.nr)-1)*20, restore = TRUE)
}
