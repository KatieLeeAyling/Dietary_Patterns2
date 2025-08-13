f.ask.return <-
function (automatic.ok) 
{
    if (!automatic.ok) {
        cat("*****************************\n", " Press return to continue!\n")
        readline("*****************************\n")
        return(invisible())
    }
}
