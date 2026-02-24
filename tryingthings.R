
model.textbook <- function(t, y, parms){
  with(as.list(c(y,parms)), {
    
    derivs = c(
      dx = 5*x*(1-x)-h*(1+sin(2*pi*t))
    )
    return(list(derivs))
  })
}

initvalue.1 <- c(x=0)
parms.1 <- c(h=0.8)
times <- seq(0, 100, 1)

exists("times")

out <- ode(y=initvalue.1, times = times, func = model.textbook, parms = parms.1)
