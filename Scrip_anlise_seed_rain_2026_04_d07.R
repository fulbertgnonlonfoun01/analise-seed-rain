# Fulbertgnonlonfoun@gmail.com #
# Leec/unesp/RC
#2026_04_d07
# Gamm e Modelos_geral- -----------------------------------------------------
#Pacotes utilizados
################################################################################
#               INSTALAÇÃO E CARREGAMENTO DE PACOTES NECESSÁRIOS               #
################################################################################

#install.packages("conflicted")
library(conflicted)
conflict_prefer("error")

#Pacotes utilizados
pacotes <- c("plotly","tidyverse","ggrepel","fastDummies","knitr","kableExtra",
             "splines","reshape2","PerformanceAnalytics","correlation","see",
             "ggraph","psych","nortest","rgl","car","ggside","tidyquant","olsrr",
             "jtools","ggstance","magick","cowplot","emojifont","beepr","Rcpp",
             "equatiomatic", "vegan", "raster", "GGally", "reshape", 
             "hrbrthemes", "ggplot2","viridis", "dplyr", "ellipse","rsvg",
             "RColorBrewer","metan", "FactoMineR", "factoextra", "devtools",
             "ggpubr","backports","psych", "shadowtext", "grid", "bbmle", 
             "visdat","lattice", "RVAideMemoire", "DHARMa", "performance", 
             "MuMIn", "piecewiseSEM", "MASS","ggExtra", "Rmisc","emmeans",
             "sjPlot", "bbmle", "glmmTMB", "ordinal", "car", "ecolottery", 
             "naniar", "vcd", "generalhoslem", "loo", "gridExtra","rsq","visreg", 
             "mgcv", "AICcmodavg", "openxlsx", "ggpmisc", "patchwork", 
             "voxel", "svglite", "ggpubr", "sjPlot", "bbmle", "ggExtra")

options(rgl.debug = TRUE)

if(sum(as.numeric(!pacotes %in% installed.packages())) != 0){
  instalador <- pacotes[!pacotes %in% installed.packages()]
  for(i in 1:length(instalador)) {
    install.packages(instalador, dependencies = T)
    break()}
  sapply(pacotes, require, character = T) 
} else {
  sapply(pacotes, require, character = T)}


# - -----------------------------------------------------------------------
# Apagar as listas
rm(list=ls())
# Escolher o directorio
setwd("C:")
# verificar o diretorio  
getwd()
# listar os arquivos
dir()
# importar os dados
dados<-read.xlsx("Tabelas_metricas_camp_03.xlsx", colNames = T, sep.names = "\t")
str(dados)


# - -----------------------------------------------------------------------
################################################################################
##########################Abundance ~ metrics###################################
# importar os dados
dados<-read.xlsx("Tabelas_metricas_camp_03.xlsx", colNames = T, sep.names = "\t")
str(dados)


Abun_Forest_cover <- ggplot(dados, aes(x = Forest_cover_2km, y = Abundance_total)) +
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x,
              colour = "black", fill = "lightgray") +
  labs(x = "Forest cover (%)", y = "Abundance of seed rain") +
  labs(title = "(a)") +
  theme_classic2(base_size = 10) +
  svg("Abun_Forest_cover.svg", width = 8, height = 6)  
print(Abun_Forest_cover)  
dev.off()
# - -----------------------------------------------------------------------

Abun_con <- ggplot(dados, aes(x = Connectivity_1km, y = Abundance_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Connectivity (%)", y = "Abundance of seed rain")+ 
  labs(title = "(b) ") +
  theme_classic2(base_size = 10) +
svg("Abun_con.svg")
Abun_con
dev.off()

# - -----------------------------------------------------------------------

Abun_te <- ggplot(dados, aes(x = Total_edge_1km, y = Abundance_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Total edge (m)", y = "Abundance of seed rain")+
  labs(title = "(c) ") +
  theme_classic2(base_size = 10)

svg("Abun_te.svg")
Abun_te
dev.off()

# - -----------------------------------------------------------------------
Abun_het <- ggplot(dados, aes(x = Heterogeneity_1km, y = Abundance_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Heterogeneity", y = "Abundance of seed rain")+
  labs(title = "(d)") +
  theme_classic2(base_size = 10)

svg("Abun_het.svg")
Abun_het
dev.off()

# - -----------------------------------------------------------------------
# SVG graphics device
svg("Graficos_seed_Abundancia.svg")
# Code of the plot
grid.arrange(Abun_Forest_cover,Abun_con, Abun_te, Abun_het , ncol = 2)
# Close the graphics device
dev.off() 
######################richness ~ metrics####################################

Riq_Forest_cover <- ggplot(dados, aes(x = Forest_cover_500m, y = Richness_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Forest cover (%)", y = "Richness of seed rain") + 
  labs(title = "(e)") +
  theme_classic2(base_size = 10) 
svg("Riq_Forest_cover.svg")
Riq_Forest_cover
dev.off()

# - -----------------------------------------------------------------------

Riq_con <- ggplot(dados, aes(x = Connectivity_5km, y = Richness_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Connectivity (%)", y = "Richness of seed rain") + 
  labs(title = "(f)") +
  theme_classic2(base_size = 10)

svg("Riq_con.svg")
Riq_con
dev.off()

# - -----------------------------------------------------------------------

Riq_te <- ggplot(dados, aes(x = Total_edge_1km, y = Richness_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Total edge (m)", y = "Richness of seed rain") + 
  labs(title = "(g)") +
  theme_classic2(base_size = 10)

svg("Riq_te.svg")
Riq_te
dev.off()

# - -----------------------------------------------------------------------

Riq_het <- ggplot(dados, aes(x = Heterogeneity_5km, y = Richness_total)) + 
  geom_smooth(method = "glm", se = TRUE, formula = y ~ x, 
              colour = "black", fill = "lightgray") + 
  labs(x = "Heterogeneity", y = "Richness of seed rain") +
  labs(title = "(h)") +
  theme_classic2(base_size = 10)

svg("Riq_het.svg")
Riq_het
dev.off()

# SVG graphics device
svg("Graficos_seed_Riqueza.svg")
# Code of the plot
grid.arrange(Riq_Forest_cover, Riq_con , Riq_te , Riq_het , ncol = 2)
# Close the graphics device
dev.off() 

################################################################################
#                       importar os dados PARA SINDROMES                       #                                 
################################################################################

dados<-read.xlsx("Tabelas_metricas_camp_03_anemo_auto_zooc_comparacao.xlsx", colNames = T, sep.names = "\t")
str(dados)

# Gerar tabela
tabela_html <- dados %>%
  kable() %>%
  kable_styling(bootstrap_options = "striped", full_width = TRUE, font_size = 22)
save_kable(tabela_html, file = "tabela.html")

############
Summary_dados <- summary(dados)
tabela <- kable(Summary_dados)
tabela_estilizada <- tabela %>%
  kable_styling(bootstrap_options = "striped",
                full_width = TRUE,
                font_size = 12)
save_kable(tabela_estilizada, "C:/Fulbert_Dados/02_Mestrado/00_Projeto_Mestrado/12_Analises_3_campanha/summary_dados.html")
glimpse(dados)

#https://github.com/phuais/multifit/blob/master/manual_EN.pdf
multifit <- function(mod, multief, data, formula = NULL, args = NULL, criterion = "AIC", site_id = NULL,
                     signif = TRUE, alpha = 0.05, plot_est = FALSE, print_sum = FALSE,
                     xlab = "Radius [km]", ylab = NULL, labels = NULL, type = "b", pch = c(1, 16)){
  
  # Arguments checking
  if(!is.character(mod) || length(mod) != 1) stop("Argument mod must be a character of length 1")
  if(!is.character(multief)) stop("Argument multief must be a character vector")
  if(!is.null(args)){ if(!is.character(args)) stop("Argument args must be NULL or a character vector") }
  if(is.character(criterion)){
    if(length(criterion) == 1){
      if(!criterion %in% c("AIC", "BIC", "R2")){
        stop("Argument criterion must be one of the following: 'AIC', 'BIC' or 'R2', or a user-defined function")
      }
    } else {
      if(!is.function(tryCatch(eval(parse(text = criterion[1])), error = function(e) FALSE))){
        stop("Argument criterion does not refers to an existing function at the global environment")
      } else {
        if(!criterion[2] %in% c("max", "min")){
          stop("For user-defined functions, the second element of argument criterion must be 'max' or 'min'")
        }
      }
    }
  } else {
    stop("Argument criterion must be a character vector (one of 'AIC', 'BIC' and 'R2', or a user-defined function)")
  }
  if(!is.logical(signif) || length(signif) != 1) stop("Argument signif must be logical")
  if(!is.numeric(alpha) || !(alpha > 0 && alpha <= 1) || length(alpha) != 1) stop("Argument alpha must be a number between 0 and 1")
  if(!is.logical(print_sum) || length(print_sum) != 1) stop("Argument print_sum must be logical")
  if(!is.character(xlab) || length(xlab) != 1) stop("Argument xlab must be character of length 1")
  if(!is.null(ylab)){ if(!is.character(ylab) || length(ylab) != 1) stop("Argument ylab must be NULL or character of length 1") }
  if(!is.logical(plot_est) || length(plot_est) != 1) stop("Argument plot_est must be logical")
  if(!is.null(site_id)){ if(!is.character(site_id) || length(site_id) != 1) stop("Argument site_id must be NULL or character of length 1") }
  if(!is.null(labels)){ if(!is.character(as.character(labels))) stop("Argument labels must be NULL or a character/numeric vector") }
  if(!is.numeric(pch)) stop("Argument pch must be numeric")
  
  # Check if the function to be applied exists in the environment, as well as the necessary package loaded
  if(!is.function(tryCatch(eval(parse(text = mod)), error = function(e) FALSE))){
    mods_list <- data.frame(mods = c("lm","glm", "lmer", "glmer", "glmmadmb", "glmm.admb", "glmmTMB", "lme", "zeroinfl", "hurdle"),
                            pcks = c("stats", "stats", "lme4", "lme4", "glmmADMB", "glmmADMB", "glmmTMB", "nlme", "pscl", "pscl"))
    if(mod %in% mods_list$mods){
      pck <- mods_list$pcks[pmatch(mod, mods_list$mods)]
      if(pck %in% rownames(installed.packages())){
        load <- readline(prompt = paste("The necessary package ('", pck, "') to run the models with function '", mod, 
                                        "' is not loaded. Would you like to load it? (Yes = 1; No = 0)\n", sep = ""))
        if(load == "1"){
          load_expr <- paste("library(", pck, ", logical.return = TRUE)", sep = "")
          loading   <- eval(parse(text = load_expr))
          if(loading){
            cat(paste("multifit: package '", pck, "' was succesfully loaded\n", sep = ""))
          } else {
            stop(paste("Could not load package '", pck, "'", sep = ""))
          }
        } else {
          stop(paste("Cannot run multifit if package '", pck, "' is not loaded", sep = ""))
        }
      } else {
        stop(paste("The necessary package ('", pck, "') for function '", mod, "' is not installed. Please install it, load it and reran multifit", sep = ""))
      }
    } else {
      stop(paste("Could not find function '", mod, "'. Make sure that the necessary package is installed and loaded", sep = ""))
    }
  }
  
  # Check if the provided names for the effects exist as columns of the provided dataframe
  if(!any(multief %in% colnames(data)))
    stop("Could not find any of the multi-effects as columns of the provided data. Are you sure is correctly written?")
  if(!all(multief %in% colnames(data)))
    warning("Could not find some of the multi-effects as columns of the provided data")
  
  # Check if site_id exists as a column of dataframe
  if(!is.null(site_id)){
    if(!site_id %in% colnames(data)){
      warning("Could not find site_id as a column of the provided data, so it was taken as NULL")
      site_id <- NULL
    }
  }
  
  # Function. Expression to string conversion
  expr_depar <- function(x){ paste(deparse(x, width.cutoff = 500), collapse = "") }
  
  # Objects definition
  multief      <- factor(multief, levels = multief)
  if(!is.null(args))
    initial.args <- paste(",", paste(args, collapse = ","), sep = "")
  else
    initial.args <- NULL
  fits         <- vector("list", length(multief))
  fits.GoF     <- rep(0, length(multief))
  if(!is.null(formula)) 
    init.formula <- expr_depar(formula)
  sum.list     <- vector("list", length(multief))
  p.values     <- rep(0, length(multief))
  e.values     <- rep(0, length(multief))
  mod_warn     <- vector("list", length(multief))
  effect_warns <- NULL
  mod_mess     <- vector("list", length(multief))
  effect_mess  <- NULL
  mod_errors   <- vector()
  ele          <- FALSE
  
  # Check if 'multief' was defined as a predictor variable
  if(!grepl("multief", expr_depar(formula))){
    if(!grepl("multief", initial.args))
      stop("The formula, or the fixed effects defined in 'args', must include the expression 'multief' as a predictor variable")
  }
  
  # Function. Summary table of the predictor variable at each spatial scale
  lands_table <- function(multief, data){
    table <- data.frame(spatial_scale = as.character(multief), 
                        n             = rep(0, length(multief)),
                        min           = rep(0, length(multief)),
                        max           = rep(0, length(multief)),
                        range         = rep(0, length(multief)),
                        mean          = rep(0, length(multief)),
                        median        = rep(0, length(multief)))
    
    for(i in 1:length(multief)){
      if(!is.null(site_id)){
        unique_vec <- aggregate(data[, as.character(multief[i])] ~ data[, site_id], FUN = unique)[, 2]
        table[table$spatial_scale == multief[i], "n"]      <- length(na.omit(unique_vec))
        table[table$spatial_scale == multief[i], "mean"]   <- mean(na.omit(unique_vec))
        table[table$spatial_scale == multief[i], "median"] <- median(na.omit(unique_vec))
      } else {
        unique_vec <- unique(data[, as.character(multief[i])])
        table[table$spatial_scale == multief[i], "n"]      <- NA
        table[table$spatial_scale == multief[i], "mean"]   <- NA
        table[table$spatial_scale == multief[i], "median"] <- NA
      }
      table[table$spatial_scale == multief[i], "min"]    <- min(na.omit(unique_vec))
      table[table$spatial_scale == multief[i], "max"]    <- max(na.omit(unique_vec))
      table[table$spatial_scale == multief[i], "range"]  <- range(na.omit(unique_vec))[2] - range(na.omit(unique_vec))[1]
    }
    return(table)
  }
  
  # Function. Extract the 'Good of Fitness' (AIC, BIC or R2) value for the models
  extractGoF <- function(fitted_model, criterion){
    value <- NULL
    
    if(length(criterion) == 1){
      if(criterion == "AIC") value <- AIC(fitted_model)
      if(criterion == "BIC") value <- BIC(fitted_model)
      if(criterion == "R2")  value <- summary(fitted_model)$r.squared
    } else {
      value <- do.call(criterion[1], list(fitted_model))
    }
    
    if(is.null(value) || is.na(value)){
      if(length(criterion) == 1){
        if(grepl("quasipoisson", args) && criterion %in% c("AIC", "BIC")){
          stop("Quasipoisson models do not display AIC/BIC values.\n 
               We recommend running the models with a poisson family to get the AICs/BICs, proceed to the multi-scale analyis, 
               and then reran the selected model aside with a quasipoisson family to see the output")
        } else {
          stop(paste("Could not get the", criterion, "value for the specified models. Try another criterion?"), call. = FALSE)
        }
      } else {
        stop(paste("Could not get the '", criterion[1], "' value for the specified models. Try another criterion?", sep = ""), call. = FALSE)
      }
    } else {
      return(value)
    }
  }
  
  # Function. Extract coefficients of the models
  extract_coeff <- function(summary, i){
    coeff   <- summary$coefficients
    # If the model is a zero-inflated one (zeroinfl or hurdle from package pscl, glmmTMB from package glmmTMB, etc.)
    if(is.list(coeff)){
      opt <- names(coeff)
      if(ele == FALSE){
        ele <- readline(prompt = paste("Please, choose the type of model from where the estimated model coefficients will be extracted (", 
                                       paste(opt, ": ", 1:length(opt), sep = "", collapse = " - "),"): ", sep = ""))
        if(ele %in% as.character(1:length(opt))){
          ele   <- as.numeric(ele)
          coeff <- coeff[[ele]]
          ele   <<- ele
        } else {
          coeff <- coeff[[1]]
          ele <<- 1
          message("Could not recognise the inputted value. Option one was taken")
        }
      } else {
        coeff <- coeff[[ele]]
      }
    }
    
    # Trying to extract p.values...
    p.types <- c("Pr(>|z|)", "Pr(>|t|)", "p-value", "p.value")
    p.label <- p.types[p.types %in% colnames(coeff)]
    if(length(p.label) > 0){
      p.value <- coeff[as.character(multief[i]), p.label]
    } else {
      coeff   <- summary$tTable
      p.types <- "p-value"
      p.label <- p.types[p.types %in% colnames(coeff)]
      if(length(p.label) > 0){
        p.value <- coeff[as.character(multief[i]), p.label]
      } else {
        p.value <- NA
      }
    }
    
    # Trying to extract e.values...
    if("Estimate" %in% colnames(coeff)){
      e.value <- coeff[as.character(multief[i]), "Estimate"]
    } else {
      if("Value" %in% colnames(coeff)){
        e.value <- coeff[as.character(multief[i]), "Value"]
      } else {
        e.value <- NA
      }
    }
    out <- c(p.value, e.value)
    return(out)
  }
  
  # Function. Manage model's errors, warnings and messages
  running <- function(expr) {
    warns <- mess <- NULL
    warn_handler <- function(w) {
      warns <<- c(warns, list(w))
      invokeRestart("muffleWarning")
    }
    mess_handler <- function(m) {
      mess <<- c(mess, list(m))
      NULL
    }
    val <- suppressMessages(tryCatch(withCallingHandlers(expr, warning = warn_handler, message = mess_handler), error = function(e) e))
    out <- list(value = val, warnings = warns, messages = mess)
    return(out)
  } 
  
  # Run all models
  for(i in 1:length(multief)){
    
    # Replace the string 'multief' with the effect of each particular spatial scale
    if(!is.null(initial.args)){
      args       <- gsub("multief", paste(multief[i]), initial.args)
      args       <- gsub("\"", "", args)
    } else {
      args <- NULL
    }
    
    if(!is.null(formula)){
      formula    <- gsub("multief", paste(multief[i]), init.formula)
      formula    <- gsub("\"", "", formula)
      expression <- paste(mod, "(", formula, ", data =", deparse(substitute(data)), args, ")")
    } else {
      expression <- paste(mod, "(data =", deparse(substitute(data)), args, ")")
    }
    
    new_fit <- running(eval(parse(text = expression)))
    if(!any(class(new_fit$value) %in% c("simpleError", "error"))){
      fits[[i]]          <- new_fit$value
      fits.GoF[i]        <- extractGoF(fits[[i]], criterion)
      sum.list[[i]]      <- summary(fits[[i]])
      coeff              <- extract_coeff(sum.list[[i]], i)
      p.values[i]        <- coeff[1]
      e.values[i]        <- coeff[2]
    } else {
      fits[[i]]   <- new_fit$value
      fits.GoF[i] <- sum.list[[i]] <- p.values[i] <- NA
      mod_errors  <- append(mod_errors, as.character(multief[i]))
    }
    names(fits)[i] <- as.character(multief[i])
    if(!is.null(new_fit$warnings)){
      mod_warn[[i]] <- new_fit$warnings
      effect_warns  <- append(effect_warns, as.character(multief[i]))
    } else {
      mod_warn[[i]] <- NA
    }
    if(!is.null(new_fit$messages)){
      mod_mess[[i]] <- new_fit$messages
      effect_mess   <- append(effect_mess, as.character(multief[i]))
    } else {
      mod_mess[[i]] <- NA
    }
    names(mod_warn)[i] <- names(mod_mess)[i] <- as.character(multief[i])
  }
  if(length(mod_errors) > 0){
    if(length(mod_errors) != length(multief)){
      mod_errors <- paste(mod_errors, collapse = ", ")
      message(paste("The following model/s threw fatal errors and could not be included in the analysis: ", mod_errors, sep = ""))
    }
  }
  
  # Function. Significance extraction of estimates
  f_sign <- function(p.values){
    if(any(!is.na(p.values))){
      p.sign <- ifelse(p.values < alpha, TRUE, FALSE)
    } else {
      p.sign <- rep(0, length(p.values))
      message("p.values could not be extracted")
    }
    return(p.sign)
  }
  
  # If there are not fatal errors in all models...
  if(length(mod_errors) != length(multief)){
    # If there are GoF values to work with...
    if(is.numeric(fits.GoF)) fits.GoF[fits.GoF == Inf | fits.GoF == -Inf] <- NA
    if(any(!is.na(fits.GoF))){
      get_mfrow <- par()$mfrow
      if(plot_est){
        if(!all(is.na(e.values))){
          par(mfrow = c(1, 2))
        } else {
          plot_est <- FALSE
          message("Could not plot the estimated model coefficients cause they could not be extracted")
        }
      }
      # Plot the model selection result
      if(is.null(labels)){ 
        labels <- multief 
      } else {
        if(length(labels) != length(multief)){
          labels <- multief
          warning("Number of labels do not match with number of spatial scales. Default NULL was taken")
        }
      }
      if(signif){
        if(!all(is.na(p.values))){
          p.sign <- f_sign(p.values)
        } else {
          p.sign <- rep(0, length(p.values))
          message("p.values could not be extracted")
        }
      } else {
        p.sign <- rep(0, length(p.values))
      }
      
      temp_df <- data.frame(x = 1:length(multief), y = fits.GoF, signif = as.numeric(p.sign + 1))
      if(is.null(ylab)){
        if(criterion[1] == "R2"){ ylab <- "R-squared" } else { ylab <- criterion[1] }
      }
      plot(y ~ x, xlab = xlab, xaxt = "n", ylab = ylab, type = type, pch = pch[signif], bty = "l", data = temp_df)
      axis(1, at = 1:length(labels), labels = labels)
      title(main = "Strength of the models")
      
      # Plot estimates, if required
      if(plot_est){
        temp_df <- data.frame(x = 1:length(multief), y = e.values, signif = as.numeric(p.sign + 1)) 
        plot(y ~ x, xlab = xlab, xaxt = "n", ylab = "Estimated model coefficient", type = type, pch = pch[signif], bty = "l", data = temp_df)
        abline(0, 0, col = "gray")
        axis(1, at = 1:length(multief), labels = labels)
        title(main = "Slopes")
      }
      
      # Record plot and restablish original par options
      plot <- recordPlot()
      par(mfrow = get_mfrow)
      
      # Generate output data.frame
      summ           <- data.frame(multief, fits.GoF, Estimates = e.values, p.values = p.values)
      names(summ)[2] <- criterion[1]
      
      # Output message of the selected model
      if(length(criterion) == 1){
        if(criterion %in% c("AIC", "BIC")){
          decision_func <- "which.min"
        } else {
          decision_func <- "which.max"
        }
      } else {
        decision_func <- paste("which", criterion[2], sep = ".")
      }
      out <- as.character(summ$multief[do.call(decision_func, list(fits.GoF))])
      sum <- summary(fits[[do.call(decision_func, list(fits.GoF))]])
      message("The model including the effect '", out, "' was the best model according to the specified criterion (", 
              criterion[1], ", ", decision_func, ")")
      
    } else {
      # If it was not possible to obtain the GoF values...
      warning(paste("Could not obtain '", criterion[1], "' values, possibly due to fatal errors in all models. 
                    Check them out by typing $Models to the generated object"), call. = FALSE)
      plot <- sum <- summ <- NULL
    }
  } else {
    # If all models threw errors...
    warning("Fatal errors were found in all the models. Check them out by typing $Models to the generated object", call. = FALSE)
    plot <- sum <- summ <- NULL
  }
  
  # Generate summary table of landscape attribute at each spatial scale
  lands_summary <- lands_table(multief, data)
  
  # Print summary of the 'best' model?
  if(print_sum && !is.null(sum)) print(sum)
  
  # Warn the user of possible warnings and messages during workflow
  if(!is.null(effect_warns))
    message(paste("Warnings were found in the models with the following effects:", paste(effect_warns, collapse = ", ")))
  if(!is.null(effect_mess))
    message(paste("Messages were found in the models with the following effects:", paste(effect_mess, collapse = ", ")))
  
  # Return the final object: a list with relevant information of the analysis, including the models itself
  out_obj <- list(lands_summary = lands_summary, summary = summ, plot = plot, models = fits, warnings = mod_warn, messages = mod_mess)
  invisible(out_obj)
}
########################### Aic Abundance ######################################
library(lme4)
svg("Graficos_AIC_forest_cover_abundance.SVG", width = 30, height = 8, pointsize = 20)
# Rodar os modelos múltiplos com multifit usando Abundance como variável resposta
fits_AIC_forest_cover <- multifit(
  mod = "glm",
  multief = colnames(dados)[8:11],  # Forest cover escalas
  formula = Abundance ~ multief,
  args = c("family = poisson"),
  data = dados,
  criterion = "AIC",
  plot_est = TRUE)
# Aplicar tema com fontes grandes se o gráfico estiver disponível
if (inherits(fits_AIC_forest_cover$plot, "ggplot")) {
  fits_AIC_forest_cover_plot <- fits_AIC_forest_cover$plot + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22)
  )
  print(fits_AIC_forest_cover_plot)}
dev.off()
fits_AIC_forest_cover_plot <-  fits_AIC_forest_cover$plot# melhor escala Forest_cover_2km
# - -----------------------------------------------------------------------
svg("Graficos_AIC_total_edge_abundance.SVG", width = 30, height = 8, pointsize = 20)
# Rodar os modelos múltiplos com multifit usando Abundance como variável resposta
fits_AIC_total_edge <- multifit(
  mod = "glm",
  multief = colnames(dados)[13:16],  # Total edge escalas
  formula = Abundance ~ multief,
  args = c("family = poisson"),
  data = dados,
  criterion = "AIC",
  plot_est = TRUE)
# Aplicar tema com fontes grandes se o gráfico estiver disponível
if (inherits(fits_AIC_total_edge$plot, "ggplot")) {
  fits_AIC_total_edge_plot <- fits_AIC_total_edge$plot + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22))
  print(fits_AIC_total_edge_plot)}
dev.off()
fits_AIC_total_edge_plot <- fits_AIC_total_edge$plot# Total_edge_1km' was the best model
# - -----------------------------------------------------------------------
svg("Graficos_AIC_connectivity_abundance.SVG", width = 30, height = 8, pointsize = 20)
fits_AIC_connectivity <- multifit(
  mod = "glm",
  multief = colnames(dados)[18:22],  # Escalas de conectividade
  formula = Abundance ~ multief,
  args = c("family = poisson"),
  data = dados,
  criterion = "AIC",
  plot_est = TRUE)
# Aplicar tema com fontes grandes se o gráfico estiver disponível
if (inherits(fits_AIC_connectivity$plot, "ggplot")) {
  fits_AIC_connectivity_plot <- fits_AIC_connectivity$plot + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22))
  print(fits_AIC_connectivity_plot)}
dev.off()
fits_AIC_connectivity_plot <- fits_AIC_connectivity$plot# Connectivity_500m' was the best model
# - -----------------------------------------------------------------------
# Abrir dispositivo SVG com fonte grande
svg("Graficos_AIC_heterogeneity_abundance.SVG", width = 30, height = 08, pointsize = 20)
fits_AIC_heterogeneity <- multifit(
  mod = "glm",
  multief = colnames(dados)[23:27],  # Escalas de heterogeneidade
  formula = Abundance ~ multief,
  args = c("family = poisson"),
  data = dados,
  criterion = "AIC",
  plot_est = TRUE)
# Aplicar tema com fontes grandes se o gráfico estiver disponível
if (inherits(fits_AIC_heterogeneity$plot, "ggplot")) {
  fits_AIC_heterogeneity_plot <- fits_AIC_heterogeneity$plot + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22))
  print(fits_AIC_heterogeneity_plot)}
dev.off()

fits_AIC_heterogeneity_plot <- fits_AIC_heterogeneity$plot# Heterogeneity_1km
# - -----------------------------------------------------------------------
# Carregar pacote necessário
library(magick)
# Lê os SVGs de Abundance e converte em imagens raster
img1 <- image_read_svg("Graficos_AIC_forest_cover_abundance.SVG")
img2 <- image_read_svg("Graficos_AIC_total_edge_abundance.SVG")
img3 <- image_read_svg("Graficos_AIC_connectivity_abundance.SVG")
img4 <- image_read_svg("Graficos_AIC_heterogeneity_abundance.SVG")
# Junta as imagens verticalmente
combined_abundance <- image_append(c(img1, img2, img3, img4), stack = TRUE)
# Salva a imagem combinada
image_write(combined_abundance, path = "Graficos_AIC_Abundance_Combined.png", format = "png")



########################### Models Abundance####################################
## write the models
#nulo
m00 <- glm(Abundance~1,data=dados,family=poisson())

#1 variável de resposta y modelada em relação às variáveis preditoras x 
m01 <- glm(Abundance~Syndrome,data=dados,family=poisson())
m02 <- glm(Abundance~Forest_cover_2km,data=dados,family=poisson())
m03 <- glm(Abundance~Total_edge_1km,data=dados,family=poisson())
m04 <- glm(Abundance~Connectivity_500m,data=dados,family=poisson())
m05 <- glm(Abundance~Heterogeneity_1km,data=dados,family=poisson())

#2 variáveis aditivo: adicionando mais uma variável preditora x2
m11 <- glm(Abundance~Syndrome+Forest_cover_2km,data=dados,family=poisson())
m12 <- glm(Abundance~Syndrome+Total_edge_1km,data=dados,family=poisson())
m13 <- glm(Abundance~Syndrome+Connectivity_500m,data=dados,family=poisson())
m14 <- glm(Abundance~Syndrome+Heterogeneity_1km,data=dados,family=poisson())


#2 modelo de Interseção e Interação aditivo incluido 
#tanto o termo principal quanto os termos de interação entre as variáveis. 
m21 <- glm(Abundance~Syndrome*Forest_cover_2km,data=dados,family=poisson())
m22 <- glm(Abundance~Syndrome*Total_edge_1km,data=dados,family=poisson())
m23 <- glm(Abundance~Syndrome*Connectivity_500m,data=dados,family=poisson())
m24 <- glm(Abundance~Syndrome*Heterogeneity_1km,data=dados,family=poisson())


##todos
AICtab(m00,m01,m02, m03,m04,m05,m11,m12, m13,m14,m21,m22, m23,m24,base=TRUE, weights=TRUE)
#AIC     dAIC    df weight
#m23 39104.8     0.0 4  1     
#m13 40381.5  1276.7 3  <0.001
#m04 41679.7  2574.9 2  <0.001
#m22 41894.1  2789.2 4  <0.001
#m12 41926.6  2821.7 3  <0.001
#m03 43224.7  4119.9 2  <0.001
#m24 43836.6  4731.8 4  <0.001
#m14 43861.6  4756.8 3  <0.001
#m21 44053.3  4948.5 4  <0.001
#m11 44233.1  5128.2 3  <0.001
#m05 45159.8  6055.0 2  <0.001
#m01 45271.3  6166.5 2  <0.001
#m02 45531.2  6426.4 2  <0.001
#m00 46569.5  7464.6 1  <0.001
summary(m23)
###por preditor
AICtab(m00,m02,m11,m21,base=TRUE, weights=TRUE)#Forest_cover_2Km
#AIC     dAIC    df weight
#m21 44053.3     0.0 4  1     
#m11 44233.1   179.8 3  <0.001
#m02 45531.2  1478.0 2  <0.001
#m00 46569.5  2516.2 1  <0.001
summary(m21)
AICtab(m00,m03,m12,m22,base=TRUE, weights=TRUE)#Total_edge_1km
#AIC     dAIC    df weight
#m22 41894.1     0.0 4  1     
#m12 41926.6    32.5 3  <0.001
#m03 43224.7  1330.7 2  <0.001
#m00 46569.5  4675.4 1  <0.001
summary(m22)

AICtab(m00,m04,m13,m23,base=TRUE, weights=TRUE)#Connectivity_500m
#AIC     dAIC    df weight
#m23 39104.8     0.0 4  1     
#m13 40381.5  1276.7 3  <0.001
#m04 41679.7  2574.9 2  <0.001
#m00 46569.5  7464.6 1  <0.001
AICtab(m00,m05,m14,m24,base=TRUE, weights=TRUE)#Heterogeneity_1km
#AIC     dAIC    df weight
#m24 43836.6     0.0 4  1     
#m14 43861.6    25.0 3  <0.001
#m05 45159.8  1323.2 2  <0.001
#m00 46569.5  2732.8 1  <0.001

######################################


####################### syndrome ~ metrics #####################################

# syndrome Abundance- ----------------------------------------------------------

p <- plot_model(m21, type = "pred", terms = c( 'Forest_cover_2km',"Syndrome"))

Sin_Abun_Forest_covers <- p +  
  labs(x = "Forest cover (%)", y = "Abundance of seed rain") + 
  labs(title = "(i)") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") + 
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
svg("Sin_Abun_Forest_covers.svg")
Sin_Abun_Forest_covers
dev.off()

# - -----------------------------------------------------------------------

p <- plot_model(m23, type = "pred", terms = c( 'Connectivity_500m',"Syndrome"))

Sin_Abun_Connectivity <- p +  
  labs(x = "Connectivity (%)", y = "Abundance of seed rain") + 
  labs(title = "(j)") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") + 
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
Sin_Abun_Connectivity
svg("Sin_Abun_Connectivity.svg")
Sin_Abun_Connectivity
dev.off()

# - -----------------------------------------------------------------------

p <- plot_model(m22, type = "pred", terms = c( 'Total_edge_1km',"Syndrome"))

Sin_Abun_Total_edge <- p +  
  labs(x = "Total edge (m)", y = "Abundance of seed rain") + 
  labs(title = "(k) ") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") +
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
Sin_Abun_Total_edge
svg("Sin_Abun_Total_edge.svg")
Sin_Abun_Total_edge
dev.off()

# - -----------------------------------------------------------------------

p <- plot_model(m24, type = "pred", terms = c( 'Heterogeneity_1km',"Syndrome"))

Sin_Abun_Heterogeneity <- p +  
  labs(x = "Heterogeneity", y = "Abundance of seed rain") + 
  labs(title = "(l)") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") + 
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
svg("Sin_Abun_Heterogeneity .svg")
Sin_Abun_Heterogeneity 
dev.off()
################################################################################

# SVG graphics device
svg("Graficos_Sin_Abundance.svg")
# Code of the plot
grid.arrange(Sin_Abun_Forest_covers, Sin_Abun_Connectivity , 
             Sin_Abun_Total_edge , Sin_Abun_Heterogeneity , ncol = 2)
# Close the graphics device
dev.off() 

################################################################################
#                                                                             #
################################################################################
library(lme4)
svg("Graficos_AIC_forest_cover.SVG",  width = 30, height = 8, pointsize = 20)
fits_AIC_forest_cover <- multifit(mod = "glm", multief = colnames(dados)[7:11],
                                  formula = Richness ~ multief, args = c("family = poisson"),
                                  data = dados, criterion = "AIC", plot_est = T)
# Se multifit retorna um objeto ggplot, aplicar tema com fontes grandes
if (inherits(fits_AIC_forest_cover, "ggplot")) {
  fits_AIC_forest_cover <- fits_AIC_forest_cover + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22)
  )
  print(fits_AIC_forest_cover)
}
dev.off() 
fits_AIC_forest_cover$plot# melhor escala Forest_cover_500m
# - -----------------------------------------------------------------------

svg("Graficos_AIC_Total_edge.SVG",  width = 30, height = 8, pointsize = 20)
fits_AIC_total_edge <- multifit(mod = "glm", multief = colnames(dados)[13:16],
                                formula = Richness ~ multief, args = c("family = poisson"),
                                data = dados, criterion = "AIC", plot_est = T)
# Se multifit retorna um objeto ggplot, aplicar tema com fontes grandes
if (inherits(fits_AIC_total_edge$plot, "ggplot")) {
  fits_AIC_total_edge$plot <- fits_AIC_total_edge$plot + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22)
  )
  print(fits_AIC_total_edge$plot)
}
dev.off() 
fits_AIC_total_edge$plot# Total_edge_1km' was the best model

# - -----------------------------------------------------------------------

svg("Graficos_AIC_connectivity.SVG",  width = 30, height = 8, pointsize = 20)
fits_AIC_connectivity <- multifit(mod = "glm", multief = colnames(dados)[18:22],
                                  formula = Richness ~ multief, args = c("family = poisson"),
                                  data = dados, criterion = "AIC", plot_est = T)
# Se multifit retorna um objeto ggplot, aplicar tema com fontes grandes
if (inherits(fits_AIC_connectivity, "ggplot")) {
  fits_AIC_connectivity <- fits_AIC_connectivity + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22)
  )
  print(fits_AIC_connectivity)
}
dev.off()
fits_AIC_connectivity$plot# Connectivity_500m' was the best model

# - -----------------------------------------------------------------------

svg("Graficos_AIC_heterogeneity.SVG",  width = 30, height = 8, pointsize = 20)
fits_AIC_heterogeneity <- multifit(mod = "glm", multief = colnames(dados)[23:27],
                                   formula = Richness ~ multief, args = c("family = poisson"),
                                   data = dados, criterion = "AIC", plot_est = T)
# Se multifit retorna um objeto ggplot, aplicar tema com fontes grandes
if (inherits(fits_AIC_heterogeneity$plot, "ggplot")) {
  fits_AIC_heterogeneity$plot <- fits_AIC_heterogeneity$plot + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18),
    plot.title = element_text(size = 22)
  )
  print(fits_AIC_heterogeneity$plot)
}

dev.off()
fits_AIC_heterogeneity$plot# Heterogeneity_5km' was the best model

# - -----------------------------------------------------------------------

# Lê os SVGs e converte em imagens raster
img1 <- image_read_svg("Graficos_AIC_forest_cover.SVG")
img2 <- image_read_svg("Graficos_AIC_Total_edge.SVG")
img3 <- image_read_svg("Graficos_AIC_connectivity.SVG")
img4 <- image_read_svg("Graficos_AIC_heterogeneity.SVG")

# Combina (2x2)
#combined <- image_append(c(image_append(c(img1, img2)), image_append(c(img3, img4))), stack = TRUE)

#combined <- image_append(c( image_append(c(img1, img2)),  # Linha 1: img1 | img2
#image_append(c(img3, img4))),   stack = TRUE)   # Linha 2: img3 | img4
combined <- image_append(c(img1, img2, img3, img4), stack = TRUE)


# Salva a imagem combinada
image_write(combined, path = "Graficos_AIC_Combined.png", format = "png")


####################################################################################
## write the models
#nulo
m00 <- glm(Richness~1,data=dados,family=poisson())

#1 variável
m01 <- glm(Richness~Syndrome,data=dados,family=poisson())
m02 <- glm(Richness~Forest_cover_500m,data=dados,family=poisson())
m03 <- glm(Richness~Total_edge_1km,data=dados,family=poisson())
m04 <- glm(Richness~Connectivity_500m,data=dados,family=poisson())
m05 <- glm(Richness~Heterogeneity_5km,data=dados,family=poisson())

#2 variáveis aditivo
m11 <- glm(Richness~Syndrome+Forest_cover_500m,data=dados,family=poisson())
m12 <- glm(Richness~Syndrome+Total_edge_1km,data=dados,family=poisson())
m13 <- glm(Richness~Syndrome+Connectivity_500m,data=dados,family=poisson())
m14 <- glm(Richness~Syndrome+Heterogeneity_5km,data=dados,family=poisson())


#2 variáveis aditivo
m21 <- glm(Richness~Syndrome*Forest_cover_500m,data=dados,family=poisson())
m22 <- glm(Richness~Syndrome*Total_edge_1km,data=dados,family=poisson())
m23 <- glm(Richness~Syndrome*Connectivity_500m,data=dados,family=poisson())
m24 <- glm(Richness~Syndrome*Heterogeneity_5km,data=dados,family=poisson())


##todos
AICtab(m00,m01,m02, m03,m04,m05,m11,m12, m13,m14,m21,m22, m23,m24,base=TRUE, weights=TRUE)
#AIC   dAIC  df weight
#m04 496.4   0.0 2  0.4634# o melhor modelo é o de conectividade
#m13 497.0   0.6 3  0.3459
#m23 499.0   2.5 4  0.1303
#m03 503.1   6.6 2  0.0170
#m22 503.6   7.2 4  0.0127
#m12 503.6   7.2 3  0.0127
#m02 504.4   8.0 2  0.0085
#m11 505.0   8.6 3  0.0063
#m21 506.9  10.5 4  0.0024
#m05 510.4  14.0 2  <0.001
#m14 511.0  14.6 3  <0.001
#m24 513.0  16.6 4  <0.001
#m00 533.5  37.1 1  <0.001
#m01 534.1  37.7 2  <0.001
###por preditor
AICtab(m00,m02,m11,m21,base=TRUE, weights=TRUE)#Forest_cover_500m
#AIC   dAIC  df weight
#m02 504.4   0.0 2  0.49  
#m11 505.0   0.6 3  0.37  
#m21 506.9   2.5 4  0.14  
#m00 533.5  29.1 1  <0.001
AICtab(m00,m03,m12,m22,base=TRUE, weights=TRUE)#Total_edge_1km
# AIC   dAIC  df weight
#m03 503.1   0.0 2  0.4   glm(Richness~Total_edge_1km,data=dados,family=poisson())
#m22 503.6   0.6 4  0.3   
#m12 503.6   0.6 3  0.3   
#m00 533.5  30.5 1  <0.001
summary(m22)

AICtab(m00,m04,m13,m23,base=TRUE, weights=TRUE)#Connectivity_500m
#    AIC   dAIC  df weight
#m04 496.4   0.0 2  0.49  glm(Richness~Connectivity_500m,data=dados,family=poisson())
#m13 497.0   0.6 3  0.37  
#m23 499.0   2.5 4  0.14  
#m00 533.5  37.1 1  <0.001
AICtab(m00,m05,m14,m24,base=TRUE, weights=TRUE)#Heterogeneity_5km
#AIC   dAIC  df weight
#m05 510.4   0.0 2  0.49  glm(Richness~Heterogeneity_5km,data=dados,family=poisson())
#m14 511.0   0.6 3  0.37  
#m24 513.0   2.6 4  0.14  
#m00 533.5  23.1 1  <0.001

######################################



# syndrome Richness- ----------------------------------------------------------
p <- plot_model(m11, type = "pred", terms = c( 'Forest_cover_500m',"Syndrome"))

Sin_Rich_Forest_cover <- p +  
  labs(x = "Forest cover (%)", y = "Richness of seed rain") + 
  labs(title = "(m)") + 
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") +  
  theme(plot.title = element_text(size = rel(1))) 
Sin_Rich_Forest_cover
svg("Sin_Rich_Forest_cover.svg")
Sin_Rich_Forest_cover 
dev.off()

# - -----------------------------------------------------------------------

p <- plot_model(m13, type = "pred", terms = c( 'Connectivity_500m',"Syndrome"))

Sin_Rich_Connectivity <- p +  
  labs(x = "Connectivity (%)", y = "Richness of seed rain") + 
  labs(title = "(n) ") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") +  
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
Sin_Rich_Connectivity
svg("Sin_Rich_Connectivity.svg")
Sin_Rich_Connectivity
dev.off()

# - -----------------------------------------------------------------------

p <- plot_model(m22, type = "pred", terms = c( 'Total_edge_1km',"Syndrome"))

Sin_Rich_Total_edge <- p +  
  theme_bw() + 
  theme(panel.border = element_blank(), panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(), axis.line = element_line(colour = "black")) +
  labs(x = "Total edge (m)", y = "Richness of seed rain") + 
  labs(title = "(o)") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") +  
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
Sin_Rich_Total_edge
svg("Sin_Rich_Total_edge.svg")
Sin_Rich_Total_edge
dev.off()


# - -----------------------------------------------------------------------
p <- plot_model(m14, type = "pred", terms = c( 'Heterogeneity_5km',"Syndrome"))

Sin_Rich_Heterogeneity <- p +  
  labs(x = "Heterogeneity", y = "Richness of seed rain") + 
  labs(title = "(p)") + 
  theme_classic2(base_size = 10) +
  theme(legend.position = "none") +
  labs(color = "Syndrome") +  # Defina o novo nome da legenda aqui
  theme(plot.title = element_text(size = rel(1))) 
Sin_Rich_Heterogeneity
svg("Sin_Rich_Heterogeneity.svg")
Sin_Rich_Heterogeneity
dev.off()
###########################################################################
# SVG graphics device
svg("Graficos_Sin_Richness.svg")
# Code of the plot
grid.arrange(Sin_Rich_Forest_cover, Sin_Rich_Connectivity, 
             Sin_Rich_Total_edge , Sin_Rich_Heterogeneity  , ncol = 2)
# Close the graphics device
dev.off() 

# - -----------------------------------------------------------------------

# Junta os dois graficos 
# Arrange ggplot2 graphs with a specific width
# Abrir dispositivo gráfico SVG

svg("Graficos_sindorme_juntos.svg", width = 8, height = 12)
# Combinar os gráficos em um único layout
grid.arrange( Sin_Abun_Forest_covers, Sin_Abun_Connectivity , Sin_Abun_Total_edge , Sin_Abun_Heterogeneity,
              Sin_Rich_Forest_cover, Sin_Rich_Connectivity, Sin_Rich_Total_edge , Sin_Rich_Heterogeneity,
              ncol = 2)

dev.off()

# Abrir dispositivo gráfico SVG

# Combinar os gráficos em um único layout
svg("Graficos_Geral.svg", width = 8, height = 12)
grid.arrange( Abun_Forest_cover,Abun_con, Riq_Forest_cover, Riq_con,
              Abun_te, Abun_het, Riq_te , Riq_het,
              Sin_Abun_Forest_covers, Sin_Abun_Connectivity , Sin_Rich_Forest_cover, Sin_Rich_Connectivity,
              Sin_Abun_Total_edge, Sin_Abun_Heterogeneity, Sin_Rich_Total_edge , Sin_Rich_Heterogeneity,
              ncol = 4)

dev.off()


# - -----------------------------------------------------------------------
#########################################################################
# Etapas do pipeline completo
extract_model_stats <- function(model, name, response, predictor) {
  summ <- summary(model)
  aic <- AIC(model)
  zval <- coef(summ)[2, "z value"]  # assume 1 preditor principal
  pval <- coef(summ)[2, "Pr(>|z|)"]
  r2 <- 1 - (model$deviance / model$null.deviance)
  
  data.frame(
    Modelo = name,
    Resposta = response,
    Preditor = predictor,
    AIC = round(aic, 1),
    Z_value = round(zval, 2),
    P_value = signif(pval, 3),
    R2_pseudo = round(r2, 3),
    row.names = NULL )}


# - -----------------------------------------------------------------------
# Aplicar aos modelos de Abundance e Richness
library(dplyr)

# Modelos de Abundance
abundance_models <- list(
  m02 = m02,  # Forest_cover_2km
  m03 = m03,  # Total_edge_1km
  m04 = m04,  # Connectivity_500m
  m05 = m05,  # Heterogeneity_1km
  m11 = m11,  # Syndrome + Forest_cover_2km
  m12 = m12,  # Syndrome + Total_edge_1km
  m13 = m13,  # Syndrome + Connectivity_500m
  m14 = m14,  # Syndrome + Heterogeneity_1km
  m21 = m21,  # Syndrome * Forest_cover_2km
  m22 = m22,  # Syndrome * Total_edge_1km
  m23 = m23,  # Syndrome * Connectivity_500m
  m24 = m24   # Syndrome * Heterogeneity_1km
)

abundance_info <- c(
  "Forest_cover_2km",
  "Total_edge_1km",
  "Connectivity_500m",
  "Heterogeneity_1km",
  "Syndrome + Forest_cover_2km",
  "Syndrome + Total_edge_1km",
  "Syndrome + Connectivity_500m",
  "Syndrome + Heterogeneity_1km",
  "Syndrome * Forest_cover_2km",
  "Syndrome * Total_edge_1km",
  "Syndrome * Connectivity_500m",
  "Syndrome * Heterogeneity_1km"
)

abundance_stats <- bind_rows(
  lapply(seq_along(abundance_models), function(i)
    extract_model_stats(abundance_models[[i]], names(abundance_models)[i], "Abundance", abundance_info[i]) ))

# Modelos de Richness
richness_models <- list(
  m02 = m02,  # Forest_cover_500m
  m03 = m03,  # Total_edge_1km
  m04 = m04,  # Connectivity_500m
  m05 = m05,  # Heterogeneity_5km
  m11 = m11,  # Syndrome + Forest_cover_500m
  m12 = m12,  # Syndrome + Total_edge_1km
  m13 = m13,  # Syndrome + Connectivity_500m
  m14 = m14,  # Syndrome + Heterogeneity_5km
  m21 = m21,  # Syndrome * Forest_cover_500m
  m22 = m22,  # Syndrome * Total_edge_1km
  m23 = m23,  # Syndrome * Connectivity_500m
  m24 = m24   # Syndrome * Heterogeneity_5km
)

richness_info <- c(
  "Forest_cover_500m",
  "Total_edge_1km",
  "Connectivity_500m",
  "Heterogeneity_5km",
  "Syndrome + Forest_cover_500m",
  "Syndrome + Total_edge_1km",
  "Syndrome + Connectivity_500m",
  "Syndrome + Heterogeneity_5km",
  "Syndrome * Forest_cover_500m",
  "Syndrome * Total_edge_1km",
  "Syndrome * Connectivity_500m",
  "Syndrome * Heterogeneity_5km")

richness_stats <- bind_rows(
  lapply(seq_along(richness_models), function(i)
    extract_model_stats(richness_models[[i]], names(richness_models)[i], "Richness", richness_info[i])))

# Combinar tudo
painel_modelos <- bind_rows(abundance_stats, richness_stats)

# - -----------------------------------------------------------------------
#install.packages("ggpubr")
library(ggpubr)
# Criar tabela visual
tabela_modelos <- ggtexttable(
  painel_modelos,
  rows = NULL,
  theme = ttheme("classic"))

# - -----------------------------------------------------------------------
svg("Painel_Modelos_Ecologicos.svg")
tabela_modelos
dev.off()

# Salvar como CSV
write.csv(painel_modelos, file = "painel_modelos.csv", row.names = FALSE)
