
model.textbook <- function(t, y, parms) {
  
  x <- y[1]
  h <- parms[1]
  
  dx <- 5*x*(1 - x) - h*(1 + sin(2*pi*t))
  
  if(x <= 0 & dx < 0) dx <- 0
  
  return(list(c(dx)))
}
n <- 10

# x_init_values <- numeric(n+4)
# for (i in 1:n){
#   x_init_values[i] <- 0.318 + 0.0001*i
# }

x_init_values <- c(0.3, 0.5, 0.7, 0.9, 1)


results <- data.frame()

parms.1 <- c(h = 0.8)
times <- seq(-1, 5, by = 0.01)

for(x0 in x_init_values){
  initvalue.1 <- c(x = x0)
  
  out <- ode(y = initvalue.1,
             times = times,
             func = model.textbook,
             parms = parms.1)
  
  out_df <- as.data.frame(out)
  out_df$x0 <- x0  # mark initial condition
  results <- rbind(results, out_df)
}



ggplot(results, aes(x = time, y = x, color = factor(x0))) +
  geom_line() +
  theme_minimal() +
  labs(title = "dx/dt = 5 x (1-x) - h(1+sin(2π t))",
       x = "Time",
       y = "x(t)",
       color = "Initial x(0)")