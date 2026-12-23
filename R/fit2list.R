uniqueDotSymbol=function(nm,data,eval_env){
     base=paste0(".",nm)
     cand=base
     i=1L
     while((cand %in% names(data)) || (cand %in% names(eval_env))){
          i=i+1L
          cand=paste0(base,"_",i)
     }
     cand
}

refitModel=function(fit,formula_str,data,dots=list(),caller_env=parent.frame(),use_model_frame=FALSE){
     env=attr(fit$terms,".Environment")
     if(is.null(env)) env=caller_env
     eval_env=list2env(list(data=data),parent=env)
     f=as.formula(formula_str,env=eval_env)
     cl=fit$call
     cl$formula=f
     cl$data=quote(data)

     if(use_model_frame || "(weights)" %in% names(data) || "(offset)" %in% names(data)){
          if("subset" %in% names(cl)) cl$subset=NULL
          if(!("weights" %in% names(dots)) && "(weights)" %in% names(data) && !is.null(cl$weights)){
               cl$weights=as.name("(weights)")
          }
          if(!("offset" %in% names(dots)) && "(offset)" %in% names(data) && !is.null(cl$offset)){
               cl$offset=as.name("(offset)")
          }
     }

     na_idx=attr(data,"na.action")
     if(is.null(na_idx)) na_idx=fit$na.action

     for(nm in names(dots)){
          if(!nzchar(nm)) next
          arg=dots[[nm]]
          if(is.symbol(arg) && (as.character(arg) %in% names(data))){
               cl[[nm]]=arg
               next
          }

          can_keep_sym=is.symbol(arg) && !(as.character(arg) %in% c(names(data),names(eval_env)))
          val=if(can_keep_sym){
               eval(arg,envir=caller_env)
          } else{
               eval(arg,envir=data,enclos=caller_env)
          }

          if(is.null(val)){
               if(nm %in% names(cl)) cl[[nm]]=NULL
               next
          }

          aligned=FALSE
          if(is.null(fit$call$data) && nm %in% c("weights","offset") && is.numeric(val)){
               if(length(val)!=nrow(data)){
                    if(!is.null(na_idx) && length(na_idx)>0 && length(val)==nrow(data)+length(na_idx)){
                         val=val[-as.integer(na_idx)]
                         aligned=TRUE
                    } else{
                         stop(sprintf("Length of '%s' (%d) must match complete-case model frame rows (%d) when fit has no data argument.",nm,length(val),nrow(data)),call.=FALSE)
                    }
               }
          }

          if(can_keep_sym && !aligned){
               eval_env[[as.character(arg)]]=val
               cl[[nm]]=arg
          } else if(is.atomic(val) && length(val)==1L){
               cl[[nm]]=val
          } else{
               sym_name=uniqueDotSymbol(nm,data,eval_env)
               eval_env[[sym_name]]=val
               cl[[nm]]=as.name(sym_name)
          }
     }

     eval(cl,envir=eval_env)
}

#' Make a list of univariable model with multivariable regression model
#' @param fit An object of class "lm" or "glm"
#' @param ... Further arguments to be passed to \code{\link[stats]{lm}} or \code{\link[stats]{glm}}
#' @importFrom purrr map
#' @export
#' @return An object of class "fitlist" which is a list of objects of class "lm" or "glm"
#' @examples
#' library(survival)
#' data(cancer)
#' fit=glm(status~rx+sex+age+obstruct+nodes,data=colon,family="binomial")
#' fit2list(fit)
#' fit=lm(mpg~wt*hp+am,data=mtcars)
#' fit2list(fit)
fit2list=function(fit,...){
     # method = "likelihood"; vanilla = TRUE; threshold = 0.2; digits = NULL

     data=fit2model(fit)
     xvars = attr(fit$terms, "term.labels")
     yvar = as.character(attr(fit$terms, "variables"))[2]
     dots=as.list(substitute(list(...)))[-1L]
     caller_env=parent.frame()
     fitlist=map(xvars,function(x){
          myformula=paste0(yvar,"~",x)
          refitModel(fit,myformula,data=data,dots=dots,caller_env=caller_env)
     })
     class(fitlist)="fitlist"
     fitlist

}
