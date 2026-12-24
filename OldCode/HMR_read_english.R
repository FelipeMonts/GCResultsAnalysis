.HMR.read<-function(filename,dec,sep)
{
  ## Input
  ## -----
  ## filename: A text string containing the file name. It is assumed that the data directory has already been set with 'setwd'.
  ##           The data file must be organized in five columns and satisfy the following conditions:
  ##
  ##           1. The contents of row 1 are ignored - can optionally be used for variable names or other help text.
  ##           2. The columns contain (1st-5th):
  ##                - Series name (text string)
  ##                - Chamber volume
  ##                - Chamber cross-sectional area
  ##                - Sampling times
  ##                - Measured concentrations
  ##           3. The series name identifies the individual data series, so different data series MUST have different
  ##              series names. Volume and area must contain positive numbers that are constant within the individual data
  ##              series. The contents of columns 1-3 are thus constant within a series name. The sampling times
  ##              must be (strictly) increasing numbers, and the first time must be zero. The measured concentrations must
  ##              be positive numbers, and missing values are not allowed.
  ##           4. No requirements are placed on physical units.
  ##
  ## dec     : Decimal separator.
  ## sep     : Column separator.

  ## The basic import using 'read.table'
  ## -----------------------------------
  Rdata<-try(read.table(file=filename,header=FALSE,skip=1,blank.lines.skip=TRUE,
  dec=dec,sep=sep,col.names=c('serie','V','A','tid','konc'),
  colClasses=c('character','numeric','numeric','numeric','numeric')),silent=TRUE)

  ## Further data checks
  ## -------------------
  ##
  ## ASSUMPTION  : 'serie' defines the data series
  ##
  ## Checks:
  ##
  ##   1. 'V' and 'A' are constant within 'serie'
  ##   2. At least 3 obs. of 'V', 'A', 'tid' and 'konc' within 'serie'
  ##   3. No 'NA' in 'V', 'A', 'tid' or 'konc'
  ##   4. No 'Inf' or '-Inf' in 'V', 'A', 'tid' or 'konc'
  ##   5. No negative values in 'V', 'A' or 'konc'
  ##   6. The values of 'tid' must be positive and increasing
  FATAL<-FALSE
  if (inherits(Rdata,'try-error'))
  {
    # Elementary data error
    FATAL<-TRUE; HMRdata<-NA; nserie<-NA
  } else
  {
    # No elementary data errors
    serie<-Rdata$serie; userie<-unique(serie); nserie<-length(userie)
    V<-Rdata$V
    A<-Rdata$A
    tid<-Rdata$tid
    konc<-Rdata$konc
    nfejlserie<-0
    HMRdata<-vector(mode='list',length=nserie)
    for (i in 1:nserie)
    {
      # Local variables
      itid<-tid[serie==userie[i]]
      ikonc<-konc[serie==userie[i]]
      iV<-V[serie==userie[i]]
      iA<-A[serie==userie[i]]
      serieOK<-TRUE
      # More than one 'V' or 'A'
      if ((length(unique(iV))>1)|(length(unique(iA))>1)) {serieOK<-FALSE} else
      {
        # Fewer than 3 obs.
        if ((length(itid)<3)|(length(ikonc)<3)|(length(iV)<3)|(length(iA)<3)) {serieOK<-FALSE} else
        {
          # 'NA' in numeric variables
          if ((sum(is.na(itid))>0)|(sum(is.na(ikonc))>0)|(sum(is.na(iV))>0)|(sum(is.na(iA))>0)) {serieOK<-FALSE} else
          {
            # 'Inf' or '-Inf' in numeric variables
            if ((max(abs(itid))==Inf)|(max(abs(ikonc))==Inf)|(max(abs(iV))==Inf)|(max(abs(iA))==Inf)) {serieOK<-FALSE} else
            {
              # Non-positive values of 'V', 'A', 'konc' or 'tid'
              if ((min(iV)<=0)|(min(iA)<=0)|(min(ikonc)<=0)|(min(itid)<0)) {serieOK<-FALSE} else
              {
                # 'tid' is non-increasing
                if (min(itid[-1]-itid[-length(itid)])<=0) {serieOK<-FALSE} else
                {
                  # Data 'userie[i]' is OK!
                  HMRdata[[i]]<-list(serie=userie[i],V=unique(iV),A=unique(iA),tid=itid,konc=ikonc,status=1) # status=0: error, status=1: OK
                }
              }
            }
          }
        }
      }
      # If 'userie[i]' contains errors
      if (!serieOK) {nfejlserie<-nfejlserie+1; HMRdata[[i]]<-list(serie=userie[i],status=0)}
    }
    # If errors in all series
    if (nfejlserie==nserie) {FATAL<-TRUE; HMRdata<-NA}
  }

  ## Output
  list(nserier=nserie,HMRdata=HMRdata,FATAL=FATAL)
}
