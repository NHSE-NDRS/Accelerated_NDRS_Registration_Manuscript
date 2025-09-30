#functions in here

myfun <- function(x){
  y <- x*2
  if(y>10){
    beepr::beep(2)
    print(paste0("Congratulations, your answer of ",y, "is more than 10!"))
}
}
