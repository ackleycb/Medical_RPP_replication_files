
#--------------------------------------------------------------
# get_reg_output()
#
# Constructs and executes a call to fixest::feols() and returns cleaned output.
# Regresses `yvar_in` on `xvars_in` with fixed effects `x_fes_in`, optionally
# weighted and clustered.
#
# Arguments
#   dta         data frame to estimate on
#   yvar_in     LHS variable name (string), e.g. 'lallpay'
#   xvars_in    RHS terms as a formula string, e.g. "i(yr) + i(state_cd,'WV')"
#   x_fes_in    fixed-effect terms as a formula string, e.g. "proc_cd + procmod"
#   samp_rest   free-text tag recorded in `samp_notes` (identifies the sample)
#   geovar      variable used for clustered standard errors (e.g. 'state_cd')
#   ses         standard-error type: 'cluster' or 'hetero'
#   weights_in  regression weight variable name, or NULL for unweighted
#   get_rpp     if TRUE, also return the state-normalized price-level table
#               (`rpp_ests`). Extraction keys on the "state_cd" fixed effect.
#   clean_state [superset/HCCI option] if TRUE, replace the returned coefficient
#               table with a provider-state ("prov_state") cleaned table.
#   get_vol     [superset/HCCI option] NULL = off (default). If TRUE, append a
#               `claim_count` column equal to the summed `volume`; if FALSE,
#               `claim_count` = number of rows. Leave NULL for the analysis
#               stage (whose inpatient data has no `volume` column).
#
# Value
#   list(all_ests = <coefficient table>, rpp_ests = <normalized price levels>)
#--------------------------------------------------------------
get_reg_output <- function(
    dta,
    yvar_in,
    xvars_in,
    x_fes_in,
    samp_rest='',
    geovar = '',
    ses = 'cluster',
    weights_in='volume',
    get_rpp = TRUE,
    clean_state = FALSE,
    get_vol = NULL){


  yvar <- yvar_in
  xvars <- xvars_in
  x_fes <- x_fes_in
  full_model <- paste0(yvar,"~",xvars,"|",x_fes)

  # Assemble the argument list for feols() dynamically so weights / SE type are
  # only added when requested.
  arg_list <- list(fml=as.formula(full_model),data=dta)

  if(!is.null(weights_in)){arg_list = append(arg_list,list(weights = dta %>% select(!!sym(weights_in)) %>% pull()))}

  if(ses=='cluster'){arg_list = append(arg_list,list(cluster=geovar))}
  if(ses == 'hetero'){arg_list = append(arg_list,list(vcov='hetero'))}

  fit_i <- try(
    do.call(feols,arg_list)
  )
  gc()

  if (class(fit_i) == "try-error") {
   stop("An error occurred")
  }

  # Tidy the coefficient table and append model fit statistics + a metadata
  # block recording exactly which specification produced these estimates.
  sdat_coefs_out <- tidy(fit_i) %>%
    select(term,estimate,std.error) %>%
    bind_rows(
      glance(fit_i) %>% select(r.squared) %>% rename(estimate=r.squared) %>% mutate(std.error=0,term='r.squared'),
      glance(fit_i) %>% select(adj.r.squared) %>% rename(estimate=adj.r.squared) %>% mutate(std.error=0,term='adj.r.squared'),
      glance(fit_i) %>% select(nobs) %>% rename(estimate=nobs) %>% mutate(std.error=0,term='nobs')
      ) %>%
        mutate(
          model_yvar = yvar,
          model_xvars=xvars,
          model_fes = x_fes,
          ses_type=ses,
          model_weights = ifelse(is.null(weights_in),'none',weights_in),
          samp_notes = samp_rest
        )

  #------------------------------------------------------------
  # [Superset / HCCI option] Attach a claim_count column.
  #   get_vol = TRUE  -> summed regression volume
  #   get_vol = FALSE -> number of observations (rows)
  #   get_vol = NULL  -> skip (analysis-stage default)
  #------------------------------------------------------------
  if(!is.null(get_vol)){
    if(get_vol == TRUE){
      tv <- sum(dta %>% select(volume) %>% pull(), na.rm = TRUE)
      sdat_coefs_out <- sdat_coefs_out %>% mutate(claim_count = tv)
    }
    if(get_vol == FALSE){
      sdat_coefs_out <- sdat_coefs_out %>% mutate(claim_count = nrow(dta))
    }
  }

  #------------------------------------------------------------
  # [Superset / HCCI option] Replace the coefficient table with a cleaned
  # provider-state ("prov_state") fixed-effect table (price levels relative to
  # the WV reference). Off by default; not used by the current pipeline.
  #------------------------------------------------------------
  if(clean_state == TRUE){
    sdat_coefs_out <- sdat_coefs_out %>%
      filter(str_detect(term,"prov_state")) %>%
      mutate(term = str_remove(term,"prov_state::"),
             delta_hat = exp(estimate)) %>%
      bind_rows(
        data.frame(term='WV',estimate=0,std.error=0,delta_hat=1)
      ) %>%
      mutate(
        delta_hat_se = std.error*exp(estimate),
        price_quintile = ntile(delta_hat,5)
      )
  }

  #------------------------------------------------------------
  # Cleaned, state-normalized price levels (`rpp_ests`).
  #   1. Keep the state_cd fixed effects and exponentiate  -> intermediate p_s
  #   2. Add the reference state (WV) with delta_hat = 1
  #   3. Normalize by the mean across states               -> price level PL_s
  #------------------------------------------------------------
  sdat_coefs_rpp <- c()
  if(get_rpp==TRUE){
    sdat_coefs_rpp <- sdat_coefs_out %>%
      filter(str_detect(term,"state_cd")) %>%
      mutate(
        term = str_remove(term,"state_cd::"),
        delta_hat = exp(estimate)
             ) %>%
      bind_rows(
        data.frame(term="WV",estime=0,std.error=0,delta_hat=1)
      ) %>%
      mutate(
        delta_hat_se = std.error*exp(estimate),
        price_quintile = ntile(delta_hat,5),
        delta_mean = mean(delta_hat),
        delta_hat_norm = delta_hat/delta_mean,
      ) %>% select(term,estimate,std.error,delta_hat_norm,delta_hat_se,price_quintile)
  }


  return(list(all_ests = sdat_coefs_out, rpp_ests = sdat_coefs_rpp))



}



#--------------------------------------------------------------
# geo_coef_plot()
# Extract just the geographic fixed-effect estimates (keyed on `geovar`) and
# plot them (exponentiated) as points with +/- 2 SE error bars.
#--------------------------------------------------------------
geo_coef_plot <- function(
    ests,
    geovar,
    yvar,
    se_var){

  ests_clean <- ests %>%
    filter(str_detect(term,geovar)) %>%
    mutate(
      term = str_remove(term,paste0(geovar,"::")),
      delta_hat = exp(estimate)
    ) %>%
    bind_rows(
      data.frame(term="WV",estime=0,std.error=0,delta_hat=1)
    ) %>%
    mutate(
      delta_hat_se = std.error*exp(estimate),
      price_quintile = ntile(delta_hat,5)
    ) %>%
    arrange(desc(delta_hat))

  g1 <- ggplot(ests_clean,aes(x = !!sym(yvar),y=term)) +
    geom_point() +
    scale_y_discrete(limits = ests_clean$term) +
    geom_errorbar(aes(xmin=!!sym(yvar) - 2*!!sym(se_var), xmax = !!sym(yvar) + 2*!!sym(se_var))) +
    theme_bw()

  return(g1)
}


#--------------------------------------------------------------
# ord_coef_plot()
# Plot an already-ordered coefficient table (`term` supplies the y-axis order)
# as points with +/- 2 SE error bars. (Ported from control_programs_hcci.R.)
#--------------------------------------------------------------
ord_coef_plot <- function(ests,yvar,se_var){
  g1 <- ggplot(ests,aes(x = !!sym(yvar),y=term)) +
    geom_point() +
    scale_y_discrete(limits = ests$term) +
    geom_errorbar(aes(xmin=!!sym(yvar)-2*!!sym(se_var),xmax = !!sym(yvar)+2*!!sym(se_var))) +
    theme_bw()
  return(g1)
}
