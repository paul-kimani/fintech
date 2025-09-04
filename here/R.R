#creating a sample space for a dice roll
dice_roll <- c("1","2","3","4","5","6")
dice_roll
pwr_set <- function(set){
  n <- length(set)
  result <- list()
  for(i in 0:n) {
    result <- c(result, combn(set, i , simplify = FALSE))
  }
  return(result)
}
#example with a dice roll
F <- pwr_set(dice_roll)
P <- numeric(length(F))
F
# Split plotting area into 1 row, 2 columns
par(mfrow=c(2,2))

#Probability  measure
for(i in 1:length(F)){
  if(length(F[[i]])== 0){
    F[i] = 0
  }else{
    P[i] <- (1/6)*length(F[[i]])
  }
}
P
plot(P,
     type ="l",
     col ="green"
  )
box()

hist(P, 
     col = "gold")
box()
barplot(cumsum(P),
        col ="blue")
box()
plot(density(P),
     col = "red")
box()
#tomorrow we make a function from all this to do everything once and for all
