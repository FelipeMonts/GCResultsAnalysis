HMR<-function(filename,series=NA,dec='.',sep=';',SatPct=NA,SatTimeMin=NA,pfvar=NA,pfalpha=0.05,LR.always=FALSE,FollowHMR=FALSE,IfNoValidHMR='No flux',IfNoFlux='No flux',IfNoSignal='No flux')
{
  ## Starts with this message
  HMRmessage<-function()
  {
    cat('\n')
    cat('NOTE: With RStudio, HMR in interactive mode (FollowHMR=FALSE) is not supported by the standard GUI,\n')
    cat('but by the X11() GUI. Interactive mode is also supported by the standard R GUI.\n')
    cat('\n')
  }
  HMRmessage(); flush.console()

  ## Input
  ## -----
  ## filename       : A text string containing the file name. It is assumed that the data directory has already been set with 'setwd'.
  ##                  The output from HMR is saved in a text file with 'HMR - ' prepended to the name.
  ## series         : A vector containing the names of the series in the data file for which an HMR analysis is desired. If 'series=NA',
  ##                  or 'series' contains an 'NA', the entire data file is analyzed.
  ## dec            : Decimal separator in the data file, '.' or ','. Default: '.'.
  ## sep            : Column separator in the data file, ';' or ','. Default: ';'.
  ## SatPct,        : The possible values of 'kappa' can be bounded from above by specifying a saturation percentage, 'SatPct', and the time of its
  ## SatTimeMin       earliest occurrence, 'SatTimeMin'. That is: 'kappa' is bounded by asserting that saturation 'SatPct' occurs no earlier than
  ##                  time 'SatTimeMin'. Default for both is 'NA', corresponding to no bound on 'kappa'.
  ## pfvar          : The variance of measurements from a location with no flux. Used for filtering out ('prefiltering') series without 'signal'.
  ##                  Filtering can be disabled by choosing 'NA'. Default: 'NA'.
  ## pfalpha        : The risk of a type I error in the 'prefiltering' test. Default: 0.05.
  ## LR.always      : If TRUE, LR is always performed in addition to the analysis the user has chosen. Default: FALSE.
  ## FollowHMR      : If TRUE, the user's choice of analysis is overridden, and HMR's recommendations are followed. Default: FALSE.
  ## IfNoValidHMR   : Automatic choice of method ('LR'/'No flux') if 'FollowHMR=TRUE' and no HM analysis can be performed. Default: 'No flux'.
  ## IfNoFlux       : Automatic choice of method ('LR'/'No flux') if 'FollowHMR=TRUE' and the MSE criterion says 'No flux'. Default: 'No flux'.
  ## IfNoSignal     : Automatic choice of method ('LR'/'No flux') if 'FollowHMR=TRUE' and the 'prefiltering' test says 'noise'. Default: 'No flux'.

  ## Parameters - currently cannot be changed
  ## ----------------------------------------
  ## MSE.zero          : Negligibility threshold for MSE. Default is 10 times the machine precision.
  ## bracketing.tol    : Convergence criterion in the search for the maximal kappa interval. Default: 1e-7.
  ## bracketing.maxiter: Ditto. Default: 1000.
  ## ngrid             : Number of points in grid searches. Must be at least 100. Default: 1000.
  ## xtxt              : Text for the x-axis.
  ## ytxt              : Text for the y-axis.
  ## kappa.fixed       : If TRUE, the estimation uncertainty of 'kappa' is not included in the standard error of the flux; otherwise it is.
  MSE.zero<-10*max(.Machine$double.eps,.Machine$double.neg.eps)
  bracketing.tol<-1e-7
  bracketing.maxiter<-1000
  ngrid<-1000
  xtxt<-'Time since deployment'
  ytxt<-'Chamber concentration'
  kappa.fixed<-FALSE

  ## Function to check for 'NA', '-Inf' or 'Inf' in numeric vectors
  xOK<-function(x) # Returns 'TRUE' if 'x' contains no 'NA', '-Inf' or 'Inf'; otherwise 'FALSE'
  {
    OK<-TRUE
    if (sum(is.na(x))>0) {OK<-FALSE} else {if (max(abs(x))==Inf) {OK<-FALSE}}
    OK
  }

  ## My version of 'sprintf'
  mysprintf<-function(x)
  {
    if (!is.na(x))
    {
      d<-unlist(strsplit(x=sprintf('%.3e',x),split='.',fixed=TRUE))
      dum<-paste(d[1],d[2],sep=dec)
    } else {dum<-'NA'}
    dum
  }

  ## Checks for errors in input
  ##   1. 'filename' must be a text string of length one. Whether it points to an existing file is left to R.
  ##   2. 'series' must be a non-empty text string or 'NA'.
  ##   3. 'dec' must be '.' or ','.
  ##   4. 'sep' must be ';' or ','.
  ##   5. 'dec' and 'sep' must not both be ','.
  ##   6. 'LR.always' and 'FollowHMR' must be 'TRUE' or 'FALSE'.
  ##   7. 'pfalpha' must belong to (0,1) and 'pfvar' must be positive or 'NA'.
  ##   8. 'IfNoValidHMR', 'IfNoSignal' and 'IfNoFlux' must be 'LR' or 'No flux'
  ##   9. 'SatPct' and 'SatTimeMin' must either both be 'NA' or belong to (0,100) and (0,infinity), respectively.

  # Checks 'filename'
  if ((length(filename)!=1)|(!is.character(filename))) {FATAL<-TRUE} else
  {
    # Checks 'series'
    if (!(((sum(is.na(series))==1)&(length(series)==1))|((length(series)>0)&(is.character(series))))) {FATAL<-TRUE} else
    {
      # Checks 'dec' and 'sep' - 1st time
      if (!((is.character(dec))&(length(dec)==1)&(is.character(sep))&(length(sep)==1))) {FATAL<-TRUE} else
      {
        # Checks 'dec' and 'sep' - 2nd time
        if (!(((dec=='.')|(dec==','))&((sep==';')|(sep==',')))) {FATAL<-TRUE} else
        {
          # Checks 'dec' and 'sep' - 3rd time
          if ((dec==',')&(sep==',')) {FATAL<-TRUE} else
          {
            # Checks 'LR.always' and 'FollowHMR'
            if (!(is.logical(FollowHMR)&is.logical(LR.always))) {FATAL<-TRUE} else
            {
              # Checks 'pfalpha' and 'pfvar' - 1st time
              if (!((is.numeric(pfalpha))&(length(pfalpha)==1)&((is.na(pfvar))|((!is.na(pfvar))&(is.numeric(pfvar))&(length(pfvar)==1))))) {FATAL<-TRUE} else
              {
                # Checks 'pfalpha' and 'pfvar' - 2nd time
                if (!(xOK(pfalpha)&(pfalpha>0)&(pfalpha<1)&(((!is.na(pfvar))&(xOK(pfvar))&(pfvar>0))|(is.na(pfvar))))) {FATAL<-TRUE} else
                {
                  # Checks 'IfNoValidHMR', 'IfNoSignal' and 'IfNoFlux' - 1st time
                  if (!((is.character(IfNoValidHMR))&(is.character(IfNoSignal))&(is.character(IfNoFlux)))) {FATAL<-TRUE} else
                  {
                    # Checks 'IfNoValidHMR', 'IfNoSignal' and 'IfNoFlux' - 2nd time
                    if (!(((IfNoValidHMR=='LR')|(IfNoValidHMR=='No flux'))&((IfNoSignal=='LR')|(IfNoSignal=='No flux'))&((IfNoFlux=='LR')|(IfNoFlux=='No flux')))) {FATAL<-TRUE} else
                    {
                      # Checks 'SatPct' and 'SatTimeMin' - 1st time
                      if (!(((is.numeric(SatPct))&(length(SatPct)==1)&(!is.na(SatPct))&(is.numeric(SatTimeMin))&(length(SatTimeMin)==1)&(!is.na(SatTimeMin)))|(is.na(SatPct)&is.na(SatTimeMin)))) {FATAL<-TRUE} else
                      {
                        # Checks 'SatPct' and 'SatTimeMin' - 2nd time
                        if (!((xOK(SatPct)&(SatPct>0)&(SatPct<100)&xOK(SatTimeMin)&(SatPct>0))|(is.na(SatPct)&is.na(SatTimeMin)))) {FATAL<-TRUE} else
                        {
                          # Input parameters are OK!
                          FATAL<-FALSE
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        }
      }
    }
  }

  ## Can we continue?
  if (FATAL)
  {
    Comment<-'Error in input parameters'
  } else
  {
    ## Data import
    oldOutDec<-getOption('OutDec'); options(OutDec=dec)
    testread<-.HMR.read(filename=filename,dec=dec,sep=sep)
    options(OutDec=oldOutDec)
    if (testread$FATAL) # Data could not be read
    {
      FATAL<-TRUE
      Comment<-'Data file could not be read'
    } else # Data could be read
    {
      # All data series or a subset?
      dataserier<-rep(NA,testread$nserier); for (i in 1:testread$nserier) dataserier[i]<-testread$HMRdata[[i]]$serie
      if ((sum(is.na(series))==1)&(length(series)==1)) {userie<-dataserier} else {userie<-unique(series)}
      # Does 'userie' exist in the data file, and if so where?
      # 'status=0': If the series is not in the data file, or if 'HMR.read' found errors in the data series.
      # 'status=1': The data series is in the data file, and 'HMR.read' found no errors in it.
      nserie<-length(userie)
      HMRdata<-vector(mode='list',length=nserie)
      nJA<-0
      for (i in 1:nserie)
      {
        if (sum(dataserier==userie[i])>0)
        {
          datai<-min((1:length(dataserier))[dataserier==userie[i]]) # 'min' is probably redundant
          if (testread$HMRdata[[datai]]$status>0) {nJA<-nJA+1; HMRdata[[i]]<-testread$HMRdata[[datai]]} else {HMRdata[[i]]<-list(serie=userie[i],status=0)}
        } else {HMRdata[[i]]<-list(serie=userie[i],status=0)}
      }
      # Is there any data to analyze?
      if (nJA<1)
      {
        FATAL<-TRUE
        Comment<-'Errors in all selected data series'
      } else
      # Analyzes the data found
      {
        # Starts/clears graphics window
        frame()
        # Saves 'par' options
        oldmfrow<-par('mfrow'); oldoma<-par('oma'); oldbty<-par('bty'); oldpty<-par('pty')
        # Data frames for output
        if (LR.always)
        {
          OUTPUT<-data.frame(Series='',f0=0,f0.se=0,f0.p=0,f0.lo95=0,f0.up95=0,Method='',Warning='',Prefilter='',Prefilter.p=0,SatCrit.Warning='',
          LR.f0=0,LR.f0.se=0,LR.f0.p=0,LR.f0.lo95=0,LR.f0.up95=0,LR.Warning='',stringsAsFactors=FALSE)
          colnames(OUTPUT)<-c('Series','f0','f0.se','f0.p','f0.lo95','f0.up95','Method','Warning','Prefilter','Prefilter.p','SatCrit.Warning',
          'LR.f0','LR.f0.se','LR.f0.p','LR.f0.lo95','LR.f0.up95','LR.Warning')
        } else
        {
          OUTPUT<-data.frame(Series='',f0=0,f0.se=0,f0.p=0,f0.lo95=0,f0.up95=0,Method='',Warning='',Prefilter='',Prefilter.p=0,SatCrit.Warning='',stringsAsFactors=FALSE)
          colnames(OUTPUT)<-c('Series','f0','f0.se','f0.p','f0.lo95','f0.up95','Method','Warning','Prefilter','Prefilter.p','SatCrit.Warning')
        }
        STOP<-FALSE
        for (i in 1:nserie) if (!STOP)
        {
          if (HMRdata[[i]]$status>0)
          # Data analysis
          {
            oHMR<-.HMR.fit1(tid=HMRdata[[i]]$tid,konc=HMRdata[[i]]$konc,A=HMRdata[[i]]$A,V=HMRdata[[i]]$V,serie=HMRdata[[i]]$serie,
            ngrid=ngrid,SatPct=SatPct,SatTimeMin=SatTimeMin,LR.always=LR.always,FollowHMR=FollowHMR,IfNoValidHMR=IfNoValidHMR,IfNoSignal=IfNoSignal,IfNoFlux=IfNoFlux,xtxt=xtxt,ytxt=ytxt,
            pcttxt=paste(' (',round(100*i/nserie,0),'%)',sep=''),MSE.zero=MSE.zero,bracketing.tol=bracketing.tol,bracketing.maxiter=bracketing.maxiter,kappa.fixed=kappa.fixed,
            pfvar=pfvar,pfalpha=pfalpha,dec=dec)
            if (LR.always)
              OUTPUT<-rbind(OUTPUT,c(HMRdata[[i]]$serie,mysprintf(oHMR$f0),mysprintf(oHMR$f0.se),mysprintf(oHMR$f0.p),mysprintf(oHMR$f0.lo95),
              mysprintf(oHMR$f0.up95),oHMR$method,oHMR$warning,oHMR$prefilter,mysprintf(oHMR$pfpval),oHMR$SatCritWarning,mysprintf(oHMR$LR.f0),mysprintf(oHMR$LR.f0.se),mysprintf(oHMR$LR.f0.p),
              mysprintf(oHMR$LR.f0.lo95),mysprintf(oHMR$LR.f0.up95),oHMR$LR.warning))
            else
              OUTPUT<-rbind(OUTPUT,c(HMRdata[[i]]$serie,mysprintf(oHMR$f0),mysprintf(oHMR$f0.se),mysprintf(oHMR$f0.p),mysprintf(oHMR$f0.lo95),
              mysprintf(oHMR$f0.up95),oHMR$method,oHMR$warning,oHMR$prefilter,mysprintf(oHMR$pfpval),oHMR$SatCritWarning))
            if (oHMR$warning=='Cancelled') {STOP<-TRUE}
          } else
          # No data analysis
          {
            if (LR.always)
              OUTPUT<-rbind(OUTPUT,c(HMRdata[[i]]$serie,NA,NA,NA,NA,NA,'None','Data error','None',NA,NA,NA,NA,NA,NA,NA,'Data error'))
            else
              OUTPUT<-rbind(OUTPUT,c(HMRdata[[i]]$serie,NA,NA,NA,NA,NA,'None','Data error','None',NA,NA))
          }
        }
        # Reset 'par'
        par(mfrow=oldmfrow,oma=oldoma,bty=oldbty,pty=oldpty)
      }
    }
  }

  ## Output
  if (FATAL) {Comment} else
  {
    # Results
    oldOutDec<-getOption('OutDec'); options(OutDec=dec)
    OUTPUT<-OUTPUT[-1,]
    rownames(OUTPUT)<-paste(1:dim(OUTPUT)[1],sep='')
    write.table(x=OUTPUT,file=paste('HMR - ',filename,sep=''),append=FALSE,quote=FALSE,dec=dec,sep=sep,row.names=FALSE,col.names=TRUE)
    options(OutDec=oldOutDec)
    if (FollowHMR) {cat(sep='\n'); flush.console()}
    OUTPUT
  }
}
