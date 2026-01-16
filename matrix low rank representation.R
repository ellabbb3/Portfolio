## TEMPLATE SOLUTION FILE

rm(list = ls())
# Load the data, make sure that you are in the right folder
load(file = "CW2_25.RData")
uob_email <- "kz25453@bristol.ac.uk" # TODO: change this to your Bristol email
my_seed <- as.numeric(gsub("\\D", "", uob_email))
print(my_seed)
set.seed(my_seed)
A_test <- matrix(sample(1:9), 3, 3)
V_test <- matrix(sample(1:12), 4, 3)
W_test <- matrix(sample(1:8), 4, 2)
H_test <- matrix(sample(1:6), 2, 3)
my_seed_2 <- sample(c(1, 3, 4, 5, 6))[1]
set.seed(my_seed_2)
print(my_seed_2)
V <- V[sample(nrow(V)), ]

# YOU CODE HERE
class(V)

dim(V)

range(V)


    




    
    
#--------------------------- part 1 ---------------------------------


#plots the image corresponding to the first row of V          
plot_image<- function(X, title){
  a <- matrix(X, nrow = 64, ncol = 64)
  Xrev <- t(apply(a, 2, rev))
  image(Xrev, col = gray(seq(0,1,length=256)), main = title)
  
}
#testing my function
#plot_image(V[1,], "row 1")

              
#initialises my matricies W and H
mat_init <- function(n, d, r, u1, u2){
  a <- u1[1:(n*r)]
  b <- u2[1:(r*d)]
  W <- matrix(a, nrow = n, ncol = r, byrow = TRUE)
  H <- matrix(b, nrow = r, ncol = d, byrow = TRUE)
  matrix_list = list(W,H)
  return(matrix_list)
}

#checking my function works
set.seed(123)
u1 <- runif(1e6)
u2 <- runif(1e6)
mat_init(n = 4, d = 3, r = 2, u1 = u1, u2 = u2)
              
#function to compute the Frobenius norm of a matrix A
frob <- function(A){
  
  a <- (sum(A^2))^0.5
  
  return(a)
  
  
}  
frob(A = A_test)

#function to compute the Frobenius norm of the approximation
err_frob <- function(V,W,H){
  v_hat <- W%*%H
  a <- frob(V-v_hat)
  return(a)
  
}
#testing
#err_frob(V = V_test, W = W_test, H = H_test)



up_H <- function(V,W,H,eps){
  #updating H
  H <- H *( (t(W)%*%V)/ ((t(W)%*%W%*%H)+eps))
  return(H)
  
  
}
up_W <- function(V,W,H,eps){
  #updating W
  W <- W *( (V%*%t(H))/ (W%*%H%*%(t(H))+eps))
  return(W)
}
#testing
#up_H(V = V_test, W = W_test, H = H_test, eps = 1e-9)
#up_W(V = V_test, W = W_test, H = H_test, eps = 1e-9)



#------------------------- part 2 --------------------------


lowrank_fit <- function(V, r, u1, u2, maxit, delta, eps){
  
  a0 <- +Inf
  
  
  #initialsing W and H
  matrix_list <- mat_init(nrow(V), ncol(V), r, u1,u2)
  W <- matrix_list[[1]]
  H <- matrix_list[[2]]
  
  
  
  #computing the approximation to store in alpha
  a <- err_frob(V,W,H)
  frob_error <- c(a)
    

  for(i in 1:maxit){
   
    #update W and H
    H <- up_H(V,W,H,eps)
    W <- up_W(V,W,H,eps)
    
    
    #computing the approximation to store in alpha
    a <- err_frob(V,W,H)
    frob_error <- c(frob_error,a) 
    
    #organising the formatting
    if((i%% 100)==0){
      cat("\n")
    }
    else if ((i%% 10)==0){
      cat(".")
      
    }
    
    #calculating convergence
    calc <- (abs(a0-a))/a

    
    if (calc<delta){

      cat("\n")
      cat("convergence!")
      cat("\n")
      
      
      #using break to break out of the for loop when convergence is reached
      break
      
    }
    a0 <- a 
  

  
  }
  
  #when the algorithm terminates
  
  if( i == maxit){
    cat("maxit reached!")
    cat("\n")
    
  }
    
    
  return(list(W,H,frob_error))
    
  
  }


tic <- proc.time() # using this to measure the running time

proc.time() - tic


fit_test = lowrank_fit(V = V, r = 4, u1 = u1, u2 = u2, maxit = 500, delta = 1e-3, eps = 1e-9)

#plotting the test run for fit4
plot(seq(1,(length(fit_test[[3]]))),fit_test[[3]],xlab = "num of iterations", ylab = "frobenius error", main = "frobenius error vs iteration number", type = "l")
# i am using seq to get a list of how many iterations it took to get the frob_error list
# and therefore a count of how many iterations it took


#----------------------- EXPLANATION OF GRAPH ---------------------

#The frobenius error drops sharply after the first iteration due to the correction of 
#the random initialisation, followed by a gradual convergence.
#After approximately 80 iterations, the error converges.


#-------------------------------------------------------------------
     
#------------------------- part 3 ----------------------------------


r <- c(2,4,8,16)

fitx <- lapply(r,lowrank_fit,V = V, u1 = u1, u2 = u2, maxit = 500, delta = 1e-3, eps = 1e-9)

fit2 <- fitx[[1]][[3]] #grabbing the list of frob_errors from all of fitx functions
fit4 <- fitx[[2]][[3]]
fit8 <- fitx[[3]][[3]]
fit16 <- fitx[[4]][[3]]

#i am using the length function to access the last element
#of the fit2,4,8,16 lists
rlist <- c(fit2[[length(fit2)]],fit4[[length(fit4)]],fit8[[length(fit8)]],fit16[[length(fit16)]])



plot(r, rlist, type = "l", main = "approximation model", xlab = "r values", ylab = "frob errors")

#------------------ EXPLANATION OF GRAPH ------------------------

#It is easy to infer from the graph that as the rank r increases, the reconstruction accuracy improves, and
#there are fewer approximation errors as the approximation error in the formula V = WH + E is reduced when r is larger.
#When the r values(which define how big the extracted matricies W and H will be) are a higher rank, this allows the pictures
#become more accurate and similar to the original row compared to using a matrix with a smaller rank.

#For r = 2, in each row most of the photos look the same to the previous row, which is possibly due to the fact
#that the human eye cannot differeniate images with such little detail. So the reconstructed faces look generic and blurry.

#It is only as the r values increase do the faces in each row begin to differentiate from each other
#In conclusion, the bigger the defined matrix extracted, the more similar to the original a photo will be. 
#In our original photo we had r = 64, which makes the image quite detailed. 

#However, we can already begin to see the photo coming together for r = 16, and the graph supports this with a
#low frobenius error approximation, and since r = 16 already yields very good results, it highlights how powerful a lower 
#rank may be as you are capturing most of the relevant structure with only 16/4096 of the original image information.
#----------------------------------------------------------------


#making a function to reconstruct V and apply this in my lapply 
reconstruct <- function(m){
  current_fitx <- fitx[[m]] 
  W <- current_fitx[[1]]
  H <- current_fitx[[2]]
  V <- W%*%H
  return(V)
  
}

numbers <- c(1,2,3,4)

#contains a list of the reconstructed Vs of each r = 2,4,8,16
reconstructed <- lapply(numbers, reconstruct)

#extracting each V for each r = 2,4,8,16
fit2image <- reconstructed[[1]]
fit4image <- reconstructed[[2]]
fit8image <- reconstructed[[3]]
fit16image <- reconstructed[[4]]
# 
fitimages <- list(fit2image,fit4image,fit8image,fit16image)



#creating the 3x5 grid of plots
par(mfrow = c(3, 5))

#plotting for row 1
plot_image(V[1,], title = "original row 1")
plot_image(fit2image[1,], title = "r = 2")
plot_image(fit4image[1,], title = "r = 4")
plot_image(fit8image[1,], title = "r = 8")
plot_image(fit16image[1,], title = "r = 16")

#plotting for row 2
plot_image(V[2,], title = "original row 2")
plot_image(fit2image[2,], title = "r = 2")
plot_image(fit4image[2,], title = "r = 4")
plot_image(fit8image[2,], title = "r = 8")
plot_image(fit16image[2,], title = "r = 16")

#plotting for row 3
plot_image(V[3,], title = "original row 3")
plot_image(fit2image[3,], title = "r = 2")
plot_image(fit4image[3,], title = "r = 4")
plot_image(fit8image[3,], title = "r = 8")
plot_image(fit16image[3,], title = "r = 16")





