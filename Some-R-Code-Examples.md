Apriori example

    matrix_connect4<-as.matrix (connect.4)
    # Preprocess Data for player1 ()
    bin_connect4player1<-ifelse(matrix_connect4
    == "x", 1, 0)
    # labels on the matrix dimensions
    dimnames(bin_connect4player1
    )<-list(paste("Tr",c(1:nrow(bin_connect4player1)),sep=""),
    dimnames(connect.4)[[2]])
    # run APRIORI Algorithm
    rulesPlayer1 <- apriori(bin_connect4player1, parameter = list(minlen=2, supp=0.0005, conf=0.008),
    control = list(verbose=F))
    # sort rules
    rulesPlayer1.sorted <- sort(rulesPlayer1, by="lift")
    # find redundant rules
    subset.matrix <- is.subset(rulesPlayer1.sorted, rulesPlayer1.sorted)
    subset.matrix[lower.tri(subset.matrix, diag=T)] <- NA
    redundant <- colSums(subset.matrix, na.rm=T) >= 1
    #remove redundant rules
    rulesPlayer1.pruned <- rulesPlayer1.sorted[!redundant]
    rulesPlayer1
    rulesPlayer1.pruned
    inspect(rulesPlayer1.pruned)

    #Pruning Redundant Rules

FP Growth Example

    connect.4.win <- subset(connect.4, connect.4$V43 == "win")
    connect.4.win.c <- connect.4.win[,1:42]
Next we have to convert the attributes from trinary data to binary data. Therefore we create
for each column three new columns for x, o, b. To convert the dataset I used the function we
used the function I wrote for the FP-Growth Discussion assignment
R Function:
    convertToBin <- function(M) {
    N <- matrix(numeric(0), nrow = nrow(M), ncol = ncol(M) * 3)
    for(i in 1:nrow(M))
    {
    n <- 1
    for(i2 in 1:ncol(M))
    {
    if(M[i,i2] == 'x')
    {
    N[i,n] <- 1
    }
    else
    {
    N[i,n] <- 0
    }
    if(M[i,i2] == 'o')
    {
    N[i,n + 1] <- 1
    }
    else
    {
    N[i,n + 1] <-0
    }
    if(M[i,i2] == 'b')
    {
    N[i,n + 2] <- 1
    }
    else
    
    {
    N[i,n + 2] <- 0
    }
    n <- n + 3
    }
    }
    return(N)
    }


    connect.4.win.c.bin <- convertToBin(connect.4.win.c)

At last we have to add an header end export the new dataset to process it in weka. To
create the header I wrote the following function in R


    createHeader<- function(M, v)
    {
    lenM <- ncol(M)
    lenV <- length(v)
    h <- vector(mode="character", length=lenM)
    n <- 0
    for(i in 1:(lenM/lenV))
    {
    for(i2 in 1:lenV)
    {
    h[n + i2] <- paste(i,v[i2],sep="")
    }
    n <- n + lenV
    }
    return(h)
    }


    colnames(connect.4.win.c.bin) <- createHeader(connect.4.win.c.bin, c("x", "o", "b"))
    write.csv(connect.4.win.c.bin, "connect.4.win.c.bin.csv")