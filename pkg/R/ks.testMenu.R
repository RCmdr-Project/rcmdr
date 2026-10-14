#' @name ks.testMenu
#' 
#' @title Two-sample Kolmogorov-Smirnov test
#'
#' @author Manuel Munoz-Marquez <manuel.munoz@uca.es>
#'
#' @keywords htest
#'
#' @description
#' 
#' "Statistics" -> "Non parametric test" -> "Two-sample Kolmogorov-Smirnov test..." menu entry build a command to perform a two-sample Kolmogorov-Smirnov test that compares the distribution of the two provided samples.
#'
#' The command uses the function \code{\link[stats]{ks.test}} in stats package.
#'
#' @usage NULL
#' 
#' @export
ks.testMenu <- function() {
    ## Register the menu label for translation.
    gettext("Two-sample Kolmogorov-Smirnov test...", domain="R-Rcmdr")
    ## Create the dialog and let the user choose two numeric variables.
    initializeDialog(title=gettext("Two-sample Kolmogorov-Smirnov test", domain="R-Rcmdr"))
    variablesBox1 <- variableListBox(top, Numeric(), selectmode="single", initialSelection=NULL, title=gettextRcmdr("Variable (pick one)"))
    variablesBox2 <- variableListBox(top, Numeric(), selectmode="single", initialSelection=NULL, title=gettextRcmdr("Variable (pick another one)"))
    onOK <- function(){
        ## Read the first selection and report an error if it is missing.
        x <- getSelection(variablesBox1)
        if (length(x) == 0) {
            errorCondition(recall=ks.testMenu, message=gettext("No variable were selected for first one.", domain="R-Rcmdr"))
            return()
        }
        ## Read the second selection and report an error if it is missing.
        y <- getSelection(variablesBox2)
        if (length(y) == 0) {
            errorCondition(recall=ks.testMenu, message=gettext("No variable were selected for second one.", domain="R-Rcmdr"))
            return()
        }
        ## Require two distinct variables for the two-sample test.
        if (x == y) {
            errorCondition(recall=ks.testMenu, message=gettext("First variable and second one are the same.", domain="R-Rcmdr"))
            return()
        }
        ## Close the dialog, safely format variable names, and run the test.
        closeDialog()
        xName <- deparse(as.name(x))
        yName <- deparse(as.name(y))
        doItAndPrint(paste("with(", ActiveDataSet(), ", ks.test(", xName, ", ", yName, "))", sep = ""))
        ## Return keyboard focus to the R Commander window.
        tkfocus(CommanderWindow())
    }
    ## Add standard dialog controls and arrange the variable selectors.
    OKCancelHelp(helpSubject="ks.testMenu", reset = "ks.testMenu", apply = "ks.testMenu")
    tkgrid(getFrame(variablesBox1), sticky="w", row = 1)
    tkgrid(getFrame(variablesBox2), sticky="w", row = 1, column = 1)
    tkgrid(buttonsFrame, sticky="w", columnspan = 2)
    ## Finish constructing and display the dialog.
    dialogSuffix()
}
