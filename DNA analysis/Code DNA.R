mito_fasta <- read.fasta('NC_012920.fasta')
print(mito_fasta) # the whole sequence will not be printed
mito_seq <- mito_fasta$NC_012920.1

nucleo_content <- function(x){
  pr_g <- (sum(x == "g")/length(x))*100
  pr_a <- (sum(x == "a")/length(x))*100
  pr_t <- (sum(x == "t")/length(x))*100
  pr_c <- (sum(x == "c")/length(x))*100
  cat("G:", pr_g, "% ", "A:", pr_a, "% ", "T:", pr_t, "% ", "C:", pr_c, "%")
}

create_complement <- function(x){
  mito_comp <- x
  
  mito_comp[x == "g"] <- "c" 
  mito_comp[x == "c"] <- "g"
  mito_comp[x == "t"] <- "a"
  mito_comp[x == "a"] <- "t"
  
  mito_comp <- mito_comp[length(mito_comp):1]
  
  return(mito_comp)
}

nucleo_content(mito_seq)

create_complement(mito_seq)
mito_comp <- create_complement(mito_seq)

nucleo_content(mito_comp)
