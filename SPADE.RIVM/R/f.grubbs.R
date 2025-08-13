f.grubbs <-
function (N, alfa = 0.05) 
{
    t.crit <- qt(alfa/(2 * N), N - 2)
    return((N - 1) * sqrt(t.crit^2/(N * (N - 2 + t.crit^2))))
}
