#constant + timestamp + by month + by hour + by month + hour integration 10-06-2020

options(digits = 5)

floor_dec <- function(x, level=1) {
  print("floor_dec")
  round(x - 5*10^(-level-1), level)
}

ceiling_dec <- function(x, level=1) {
  print("ceiling_dec")
  round(x + 5*10^(-level-1), level)
}


decimalnumcount <- function(x){
  print("decimalnumcount")
  stopifnot(class(x)=="character")
  x<-gsub("(.*)(\\.)|([0]*$)","",x)
  nchar(x)
}

round_any <- function(x, accuracy, f=round){
  print("round_any")
  f(x/ accuracy) * accuracy
}

ts_na_impute_slicer <- function(n, comb, newht1){
  print("ts_na_impute_slicer")
  comb %>% 
    slice(n) -> value_to_compute
  
  for (i in 1:length(newht1)) {
    newht1[i] -> newht 
    varname <- paste("ws_pl",newht ,"m_s",sep="_" )
    value_to_compute[[varname]] <- value_to_compute$value* (newht/value_to_compute$senht) ^ value_to_compute$ts_alpha_pl
  }
  
  value_to_compute %>%
    select(date_time, contains("ws_pl"))
  
}


detect_sensor_type <- function(sensor_name){
  print("detect_sensor_type")
  sensor_name %>% 
    str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_ne_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")
}
rename_number_with_point <- function(df){
  
  print("rename_number_with_point")
  df %>%
    colnames() %>% 
    enframe(name = NULL, value = "old_name") -> cn
  cn %>% 
    mutate(new_name = old_name %>% str_replace_all("([0-9]+)_([0-9])", "\\1.\\2")) -> new_name
  df %>% 
    data.table::setnames(new_name$old_name, new_name$new_name)
  return(df)
}

get_color_palette <- function(){
  print("get_color_palette")
  shear_palette <- c('#79306f','#87357a','#723b8b','#343289','#293f97','#2c53aa','#2e65bd','#3077cd','#2c75af','#297796','#298083','#297f69','#2b8f5f','#5ba13d','#97b440','#d1d445','#dbc045','#db9f45','#db7845','#dc3c46','#dc2f4f','#db2e5e','#db2e6e','#db2e91','#ff7dba','#d0d0d0','#ffffff')
  
  return(shear_palette)  
}

get_ws_for_all_ht <- function(cols){
  print("get_ws_for_all_ht")
  cols %>% 
    enframe(value = "ws") %>%
    mutate(ws_det = str_detect(ws, "ws")) %>%
    filter(ws_det == T) %>%
    mutate(ws_det = str_detect(ws, "min|max|avg|sd|vws|ti|cmb|wpd")) %>%
    filter(ws_det == F) %>%
    mutate(dig = ws %>% parse_number()) %>%
    group_by(dig) %>%
    mutate(wscount = n()) %>%
    ungroup() %>%
    mutate(det = ws %>% detect_sensor_type()) %>%
    filter(det == F | wscount == 1) %>%
    dplyr::select(ws, dig) %>% 
    pull(ws)
}

rename_unique_ws <- function (df){
  
  df %>%
    colnames() %>%
    enframe(name = NULL,
            value = "x") %>%
    mutate(row_no = row_number()) -> oldnames
  
  oldnames %>%
    mutate(l1 = x %>%
             str_detect("ws")) %>%
    filter(l1 == T) %>%
    mutate(l2 = x %>%
             str_detect("sd|min|max")) %>%
    filter(l2 == F) %>%
    mutate(l3 = x %>% str_detect("vws")) %>%
    mutate(height = x %>%
             parse_number()) %>%
    mutate(height_mts = paste(height,"meters")) %>%
    rename(sensor_name = x) %>%
    mutate(speed_type = substr(sensor_name,1, 1)) %>%
    group_by(speed_type, height) %>%
    mutate(count = n()) %>%
    ungroup() %>%
    dplyr::select(-c(l1, l2, l3), row_no) -> var_ht_count
  
  var_ht_count %>%
    filter(count == 1) %>%
    mutate(x1 = sensor_name %>%
             detect_sensor_type()) %>%
    filter(x1 == TRUE) %>%
    dplyr::select(-x1) -> dframe
  if(nrow(dframe)==0){return(df)}
  dframe %>%
    mutate(sensor_name = sensor_name %>%
             str_replace_all("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_ne_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_",'_') %>%
             str_replace_all("([0-9]+)", "\\1_")) %>%
    dplyr::select(sensor_name,row_no) -> renamed_cols
  
  oldnames %>%
    left_join(renamed_cols, by = "row_no") %>%
    mutate(sensor_name = ifelse(is.na(sensor_name) == T,
                                x, sensor_name)) %>%
    mutate(sensor_name = sensor_name %>% str_replace_all("__","_")) -> new_name
  
  
  df_renamed <- df %>% data.table::setnames(new_name$x, new_name$sensor_name)
  return(df_renamed)
}


raw_txt_read_clean_upload <- function(txt){
  print("raw_txt_read_clean")
  x <- 1:15
  y <- 0
  z <- 0
  for (val in x) {
    txt %>% 
      read_tsv(col_names = T, skip = y,locale = locale(encoding = "latin1")) -> df
    y = y+1
    df %>% names() -> dfn
    dfn[1] -> dfdt
    #if(dfdt == "Date"){
    if (dfdt == "Date/Time" || dfdt == "Timestamp"){
      z = 1
      txt %>% 
        read_tsv(col_names = T, skip = y-1,n_max = 20,locale = locale(encoding = "latin1")) -> df
      break
    }
  }
  
  if(z == 0){
    return(tibble(date_time = "No Date/Time Column"))
  }
  
  df %>% rename("Date/Time" = if_else(dfdt == "Date/Time","Date/Time","Timestamp")) -> df 
  
  return(df %>% 
           criteria_range() %>% 
           clean_names() %>% 
           #rename_unique_ws() %>% 
           rename_number_with_point() %>% 
           dplyr::select("date_time",starts_with(c("ws", "wd", "t", "p", "rh"))) %>% 
           transmute_all(function(x) ifelse(x %in% c(9999,-9999), NA, x)) %>%
           mutate(date_time = date_time %>% date_time_formater()))
}

raw_txt_read_clean <- function(txt){
  
  print("raw_txt_read_clean")
  x <- 1:15
  y<- 0
  for (val in x) {
    txt %>% 
      read_tsv(col_names = T, skip = y,locale = locale(encoding = "latin1")) -> df
    y = y+1
    df %>% names() -> dfn
    dfn[1] -> dfdt
    #if(dfdt == "Date"){
    if (dfdt == "Date/Time" || dfdt == "Timestamp"){
      txt %>% 
        read_tsv(col_names = T, skip = y-1,locale = locale(encoding = "latin1")) -> df
      break
    }
  }
  
  df %>% rename("Date/Time" = if_else(dfdt == "Date/Time","Date/Time","Timestamp")) -> df
  
  return(df %>% 
           criteria_range() %>% 
           clean_names() %>% 
           #rename_unique_ws() %>% 
           rename_number_with_point() %>% 
           dplyr::select("date_time",starts_with(c("ws", "wd" , "t", "p", "rh"))) %>%
           dplyr::select(-c(ends_with("_ti"))) %>% 
           transmute_all(function(x) ifelse(x %in% c(9999,-9999), NA, x)) %>%
           mutate(date_time = date_time %>% date_time_formater()))
}

criteria_range <- function(df){
  df %>% 
    dplyr::select("Date/Time",starts_with("WS"), starts_with("WD"), starts_with("VWS"),
                  starts_with("T"), starts_with("P"), starts_with("RH"), starts_with("AD")) %>%
    names() -> df_names
  df %>%
    dplyr::select("Date/Time",starts_with("WS"), starts_with("WD"), starts_with("VWS"),
                  starts_with("T"), starts_with("P"), starts_with("RH"), starts_with("AD")) %>%
    clean_names() %>% 
    mutate_at(vars(starts_with('ws')), ws_range_check) %>%
    mutate_at(vars(starts_with('wd')), wd_range_check) %>%
    mutate_at(vars(starts_with('ws') & ends_with ('ti')), ti_range_check) %>%
    mutate_at(vars(starts_with('vws')), vws_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('mbar')), p_mbar_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('h_pa')), p_mbar_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('kpa')), p_kpa_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('\\[Pa\\]')), p_pa_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('atm')), p_atm_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('Hg')), p_hg_range_check) %>%
    mutate_at(vars(starts_with('p')& contains('psi')), p_psi_range_check) %>%
    mutate_at(vars(starts_with('ad')), ad_range_check) %>%
    mutate_at(vars(starts_with('t')), t_range_check) %>% 
    mutate_at(vars(starts_with('rh')), rh_range_check)-> criteria_data
  length(is.na(criteria_data))
  names(criteria_data)<-df_names
  
  #criteria_data <- criteria_data[,colSums(is.na(criteria_data))<nrow(criteria_data)]
  return(criteria_data)
  
}

#Criteria Range Functions----


ws_range_check <- function(x){
  x %between% c(0,100) -> lv
  
  replace(x, !lv, NA)
}

vws_range_check <- function(x){
  x %between% c(-50,50) -> lv
  
  replace(x, !lv, NA)
}

wd_range_check <- function(x){
  x %between% c(0,360) -> lv
  
  replace(x, !lv, NA)
}

t_range_check <- function(x){
  x %between% c(-50,70) -> lv
  
  replace(x, !lv, NA)
}

ti_range_check <- function(x){
  x %between% c(0,1) -> lv
  
  replace(x, !lv, NA)
}

sd_range_check <- function(x){
  x %between% c(1,100) -> lv
  
  replace(x, !lv, NA)
}

p_mbar_range_check <- function(x){
  x %between% c(600,1800) -> lv
  
  replace(x, !lv, NA)
}

p_kpa_range_check <- function(x){
  x %between% c(60,180) -> lv
  
  replace(x, !lv, NA)
}

p_pa_range_check <- function(x){
  x %between% c(60000,180000) -> lv
  
  replace(x, !lv, NA)
}

p_atm_range_check <- function(x){
  x %between% c(-0.592,1.777) -> lv
  
  replace(x, !lv, NA)
}

p_hg_range_check <- function(x){
  x %between% c(17.718,53.154) -> lv
  
  replace(x, !lv, NA)
}

p_psi_range_check <- function(x){
  x %between% c(8.702,26.107) -> lv
  
  replace(x, !lv, NA)
}

ad_range_check <- function(x){
  x %between% c(0.5,2) -> lv
  
  replace(x, !lv, NA)
}

rh_range_check <- function(x){
  x %between% c(0,120) -> lv
  
  replace(x, !lv, NA)
}

get_predictions_from_models <- function(x,models){
  print("get_predictions_from_models")
  f1 <- function(x_vec,model,n){
    print("f1")
    tibble(x = x_vec) %>% 
      tidypredict_to_column(model) %>% 
      rename_with(~ tolower(gsub("fit", paste0("predicted_from_model_",n), .x, fixed = TRUE))) 
  }
  
  f2 <- function(n){
    print("f2")
    x %>% 
      f1(models[[n]],n) 
  }
  
  f3 <- function(){
    print("f3")
    1:length(models) %>% 
      map_dfc(f2) %>% 
      dplyr::select(-contains("..")) %>% 
      mutate(x = x) %>% 
      dplyr::select(x, everything())
  }
  
  f3()
}


rename_number_with_point <- function(df){
  df %>% 
    colnames() %>% 
    enframe(name = NULL, value = "old_name") -> cn
  cn %>% 
    mutate(new_name = old_name %>% str_replace_all("([0-9]+)_([0-9])", "\\1.\\2")) -> new_name
  df %>% 
    data.table::setnames(new_name$old_name, new_name$new_name)
  return(df)
}


if9999 <- function(x){ifelse(x == 9999, NA, x)} 

if9999_1 <- function(x){ifelse(x == -9999, NA, x)}


raw_with_mean<-function(df){
  
  
  print("winddata_mean")
  df %>%
    clean_names() %>%
    transmute_all(if9999) %>%
    transmute_all(if9999_1) %>%
    mutate(date_time = date_time %>% date_time_formater()) %>%
    # rename_unique_ws() %>% #Commented to include single sensors with direction
    rename_number_with_point() -> raw_as_wind
  
  # enframing here itself instead of new
  raw_as_wind  %>% colnames() %>% enframe(name = NULL, value = "x") -> cn_mean
  
  cn_mean %>%
    mutate(l1 = x %>% str_detect("ws")) %>%
    filter( l1== T) %>%
    mutate(l2 = str_detect(x, "_(sd|min|max|ti|vws|dispersion|wpd)_")) %>%
    filter( l2== F) %>%
    mutate(height = x %>% parse_number()) %>%
    mutate(height_mts = paste(height, 'meters')) %>%
    rename(sensor_name = x) %>%
    mutate(speed_type = substr(sensor_name,1,1)) %>%
    group_by(speed_type,height) %>%
    mutate(count = n()) %>% ungroup() %>% dplyr::select(-c(l1,l2)) -> var_ht_count
  
  
  if(max(var_ht_count$count) == 2){
    var_ht_count %>%
      filter(count == 2) %>%
      group_by(height) %>%
      summarise(ncol = sensor_name %>% glue_collapse(sep = ",")) %>%
      separate(ncol, into = c("asen", "bsen"), sep = ",") %>%
      drop_na() -> var_ht_separated
    
    #map_dfc mean calculation
    wind_mean <- function(x,y){
      mean(c(x,y), na.rm = T)
    }
    
    parallel_mean <- function(num, df1, df2) {
      df1 %>%
        slice(num) -> var_ht_sliced
      
      var_ht_sliced$asen %>%
        str_replace("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_m_|_syn_|_ne_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_", "_") -> new_mean_name
      
      df2 %>%
        mutate({{new_mean_name}} := pmap(list(UQ(sym(var_ht_sliced$asen)), UQ(sym(var_ht_sliced$bsen))), wind_mean)) %>%
        dplyr::select(!!new_mean_name) %>% unlist() %>% enframe(name = NULL, value = new_mean_name)  -> dat
      
    }
    
    # raw_as_wind %>% bind_cols(1:nrow(var_ht_separated) %>%
    #                             map_dfc(parallel_mean,var_ht_separated, raw_as_wind)) -> raw_as_wind
    #
    new_data <- 1:nrow(var_ht_separated) %>%
      map_dfc(parallel_mean,var_ht_separated, raw_as_wind)
    new_columns <- new_data %>% colnames()
    
    if(new_columns %in% colnames(raw_as_wind)) {
      # Exclude the column from df2
      raw_as_wind <- raw_as_wind[, !colnames(raw_as_wind) %in% new_columns, drop = FALSE]
    }
    
    raw_as_wind %>% bind_cols(new_data)->raw_as_wind
    
    
  }
  return(raw_as_wind)
}



# raw_with_mean <- function(df){
#   print("raw_with_mean")
#   df -> raw1 
#   df  %>% colnames() %>% enframe(name = NULL, value = "x") -> cn_mean
# 
#     cn_mean %>% 
#     mutate(l1 = x %>% str_detect("ws")) %>%
#     filter( l1== T) %>%
#     mutate(l2 = x %>% str_detect("sd|min|max|vws|ti|sd|wpd|cmb")) %>%
#     filter( l2== F) %>%
#     mutate(l3 = x %>% str_detect("vws")) %>%
#     mutate(height = x %>% parse_number()) %>%
#     mutate(height_mts = paste(height, 'meters')) %>%
#     rename(sensor_name = x) %>%
#     mutate(speed_type = substr(sensor_name,1,1)) %>%
#     group_by(speed_type,height) %>%
#     mutate(count = n()) %>% ungroup() %>% dplyr::select(-c(l1,l2,l3)) -> var_ht_count
#   
#   var_ht_count %>%
#     filter(count == 2) -> twosensors
#   
#   if(nrow(twosensors) != 0){
#     var_ht_count %>%
#       filter(count == 2) %>%
#       group_by(height) %>%
#       summarise(ncol = sensor_name %>% glue_collapse(sep = ","),.groups = 'drop') %>%
#       separate(ncol, into = c("asen", "bsen"), sep = ",") %>%
#       drop_na() -> var_ht_separated
#     
#     
#     wind_mean <- function(x,y){
#       mean(c(x,y), na.rm = T)
#     }
#     
#     parallel_mean <- function(num, df1, df2) {
#       df1 %>% 
#         slice(num) -> var_ht_sliced 
#       
#       var_ht_sliced$asen %>% 
#         str_replace("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_ne_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_", "_") -> new_mean_name
#       
#       df2 %>% 
#         mutate({{new_mean_name}} := pmap(list(UQ(sym(var_ht_sliced$asen)), UQ(sym(var_ht_sliced$bsen))), wind_mean)) %>% 
#         dplyr::select(!!new_mean_name) %>% unlist() %>% enframe(name = NULL, value = new_mean_name)  -> dat
#       
#     }
#     
#     raw1 %>% bind_cols(1:nrow(var_ht_separated) %>% 
#                          map_dfc(parallel_mean,var_ht_separated, raw1)) -> raw1
#     
#   }
#   
#   return(raw1)
# }

firstup <- function(x) {
  print("firstup")
  substr(x, 1, 1) <- toupper(substr(x, 1, 1))
  x
}

pu <- function(df,col){
  print("pu")
  df %>% 
    pull({{col}}) %>%
    unique()
}




date_time_formater <- function(x){
  
  print("date_time_formater")
  if(is.numeric(x)){
    x %>% as_datetime(origin = lubridate::origin) -> x_date
  } else {
    x %>% dmy_hm() -> x_date
  }
  
  if (is.na(x_date)){
    as.POSIXct(x,format="%Y-%m-%d %H:%M",tz="UTC")
  } else {
    x_date
  }
}

select_subset_colnames <- function(df,check_string){
  print("select_subset_colnames")
  grep(check_string, df %>% 
         colnames(), value = TRUE)
}

subset_col_vec <- function(vec,check_string){
  print("subset_col_vec")
  grep(check_string, vec, value = TRUE)
}


select_subset_cols <- function(df,param_vec){
  print("select_subset_cols")
  df %>% 
    dplyr::select(date_time, param_vec)
}

augument_with_ymd <- function(df){
  print("augument_with_ymd")
  df %>% 
    mutate(year = date_time %>% year()) %>% 
    mutate(month = date_time %>%  month()) %>% 
    mutate(day = date_time %>% day())
}

augument_with_ymdplus <- function(df){
  print("augument_with_ymdplus")
  df %>% 
    mutate(year = date_time %>% year()) %>% 
    mutate(month = date_time %>%  month()) %>% 
    mutate(day = date_time %>% day()) %>% 
    mutate(hour = date_time %>% hour()) %>%
    mutate(date_time_hr = date_time %>% substr(1,13)) %>% 
    mutate(date_time_hr = date_time_hr %>% as.POSIXct(format = "%Y-%m-%d %H")) %>% 
    mutate(date = date_time %>% date()) %>% 
    mutate(week = date_time %>% week()) %>% 
    mutate(month = format(date %>% as.Date(),"%Y-%m") ) %>% 
    mutate(month = month %>% parse_date_time( "ym"))
}

get_meta_data <- function(cols){
  print("get_meta_data")
  cols %>%
    enframe(value = "colname") %>%
    mutate(ht = colname %>% parse_number()) %>%
    mutate(
      sensor_type = case_when(
        colnames_containing2(colname,"vws") ~ "vws",
        colnames_containing2(colname,"ws") ~ "ws",
        colnames_containing2(colname,"wd") ~ "wd",
        colnames_containing2(colname,"t_") ~ "t",
        colnames_containing2(colname,"rh_") ~ "rh",
        colnames_containing2(colname,"p_") ~ "p",
        TRUE ~ "NA"
      )
    ) %>%
    mutate(
      stats_type = case_when(
        colnames_containing2(colname,"mean") ~ "mean",
        colnames_containing2(colname,"sd") ~ "sd",
        colnames_containing2(colname,"min") ~ "min",
        colnames_containing2(colname,"max") ~ "max",
        colnames_containing2(colname,"turb") ~ "turb",
        TRUE ~ "other"
      )
    )
}

get_uni_sensor_table <- function(meta_df){
  print("get_uni_sensor_table")
  meta_df %>% 
    filter(stats_type == "mean") %>% 
    group_by(ht,sensor_type) %>% 
    summarise(count = n(), .groups = 'drop') %>% 
    ungroup() %>% 
    filter(count == 1) %>% 
    mutate(mean_colname = paste0(sensor_type,"_",ht,"_","mean_m_s"))
}

get_multi_sensor_table <- function(meta_df){
  print("get_multi_sensor_table")
  meta_df %>% 
    filter(stats_type == "mean") %>% 
    group_by(ht,sensor_type) %>% 
    summarise(count = n(), .groups = 'drop') %>% 
    ungroup() %>% 
    filter(count > 1) %>% 
    mutate(mean_colname = paste0(sensor_type,"_",ht,"_","mean_m_s"))
}

get_sensor_table <- function(meta_df){
  print("get_sensor_table")
  meta_df %>% 
    filter(stats_type == "mean") %>% 
    group_by(ht,sensor_type) %>% 
    summarise(count = n(), .groups = 'drop') %>% 
    ungroup() %>% 
    mutate(mean_colname = paste0(sensor_type,"_",ht,"_","mean_m_s"))
}

get_extrapolated_wind_speed <- function(h,m){
  print("get_extrapolated_wind_speed")
  m %>% 
    predict(h %>% enframe(value = "ht")) %>% 
    exp() %>% 
    as.numeric() %>% 
    round(2)
}

get_multi_sensor_sd_table <- function(meta_df){
  print("get_multi_sensor_sd_table")
  meta_df %>% 
    filter(stats_type == "sd") %>% 
    group_by(ht,sensor_type) %>% 
    summarise(count = n(), .groups = 'drop') %>% 
    ungroup() %>% 
    filter(count > 1) %>% 
    mutate(sd_colname = paste0(sensor_type,"_",ht,"_","sd_m_s"))
}

get_multi_sensor_turb_table <- function(meta_df){
  print("get_multi_sensor_turb_table")
  meta_df %>% 
    filter(sensor_type == "ws") %>% 
    filter(stats_type %in% c("mean","sd")) %>%
    filter(colname %>% str_detect("(.*)\\d(_)(mean|sd)(.*)")) %>% 
    group_by(ht) %>% 
    summarise(newcol = colname %>% glue_collapse(sep = ","), .groups = 'drop') %>% 
    separate(newcol, into = c("ws_mean","ws_sd"), sep = ",") %>% 
    drop_na() %>% 
    mutate(turb_colname = ws_mean %>% str_replace("mean","turb")) 
}

get_multi_sensor_mean_and_sd_table <- function(meta_df){
  print("get_multi_sensor_mean_and_sd_table")
  meta_df %>% 
    filter(stats_type %in% c("mean","sd")) %>% 
    group_by(ht,sensor_type) %>% 
    summarise(count = n(), .groups = 'drop') %>% 
    ungroup() %>% 
    filter(count > 1) %>% 
    mutate(sd_colname = paste0(sensor_type,"_",ht,"_","sd_m_s"))
}

compute_mean_column_per_timestamp <- function(n,df_raw,mst){
  print("compute_mean_column_per_timestamp")
  df_raw %>% 
    dplyr::select(starts_with(mst %>% slice(n) %>% pull(sensor_type))) %>% 
    dplyr::select(contains(mst %>% slice(n) %>% pull(ht) %>% as.character())) %>% 
    dplyr::select(contains("mean")) %>% 
    mutate(s_no = row_number()) %>% 
    pivot_longer(-s_no,names_to = "names", values_to = "vals") %>% 
    group_by(s_no) %>% 
    summarise(mean_val = vals %>% mean(na.rm = TRUE), .groups = 'drop') %>% 
    pull(mean_val)
}

compute_sd_column_per_timestamp <- function(n,df_raw,mst){
  print("compute_sd_column_per_timestamp")
  df_raw %>% 
    dplyr::select(starts_with(mst %>% slice(n) %>% pull(sensor_type))) %>% 
    dplyr::select(contains(mst %>% slice(n) %>% pull(ht) %>% as.character())) %>% 
    dplyr::select(contains("sd")) %>% 
    mutate(s_no = row_number()) %>% 
    pivot_longer(-s_no,names_to = "names", values_to = "vals") %>% 
    group_by(s_no) %>% 
    summarise(sd_val = vals %>% mean(na.rm = TRUE), .groups = 'drop') %>% 
    pull(sd_val)
}


compute_turb_column_per_timestamp <- function(n,df,mst){
  print("compute_turb_column_per_timestamp")
  mst[n,-1] %>% 
    as.character() -> mst_vector
  df[,mst_vector[1:2]] -> df1
  df1[,3] <- ((df1[,2]/df1[,1]) * 100) %>% round(1)
  colnames(df1) <- mst_vector
  df1 %>% 
    return()
}

sp_fun <- function(sen1,sen2, df){
  print("sp_fun")
  
  df %>% 
    dplyr::select(date_time,sen1,sen2) -> tt
  
  if(sen1 == sen2){
    
    setnames(tt, c('date_time','sen1'))
    tt %>% 
      mutate(sensor_ratio = sen1/sen1) %>% 
      mutate(date = date(date_time)) %>% 
      mutate(month = month(date_time)) %>% 
      mutate(month = format(date,"%B") %>% factor() %>% fct_inorder() ) %>% 
      mutate(month = format(date %>% as.Date(), "%Y-%m")) %>% 
      mutate(month = month %>% parse_date_time("ym")) %>% 
      mutate(year_month = format(date,"%Y %b") %>% factor() %>% fct_inorder()) %>% 
      group_by(month) %>% 
      summarise(sensor_ratio = mean(sensor_ratio,na.rm = T), .groups = 'drop')-> d2
    
  }else{
    setnames(tt, c('date_time','sen1','sen2'))
    tt %>% 
      mutate(sensor_ratio = sen1/sen2) %>% 
      mutate(date = date(date_time)) %>% 
      mutate(month = month(date_time)) %>% 
      mutate(month = format(date,"%B") %>% factor() %>% fct_inorder() ) %>% 
      mutate(month = format(date %>% as.Date(), "%Y-%m")) %>% 
      mutate(month = month %>% parse_date_time("ym")) %>% 
      mutate(year_month = format(date,"%Y %b") %>% factor() %>% fct_inorder()) %>% 
      group_by(month) %>% 
      summarise(sensor_ratio = mean(sensor_ratio,na.rm = T), .groups = 'drop')-> d2
    
  }
  
}

colnames_containing <- function(char_vector,string){
  print("colnames_containing")
  rx_find(value = string) %>% 
    grep(char_vector, 
         value = TRUE)
}

colnames_containing2 <- function(char_vector,string){
  print("colnames_containing2")
  rx_find(value = string) %>% 
    grepl(char_vector)
}

scatter_plot2_func <- function(x_axis_ws,y_axis_ws,color_by_wd,winddata_mean,mast_name){
  tryCatch({
  print("scatter_plot2_func")
  if(x_axis_ws == y_axis_ws){
    ggplot() +
      labs(title = "Both the selected sensors are same")
  } else {
    winddata_mean -> wdat_mean
    wdat_mean %>% 
      dplyr::select(c(x_axis_ws,y_axis_ws,color_by_wd)) %>% 
      drop_na()  -> int_data_2  
    
    setnames(int_data_2, c('x','y','z'))
    
    x_axis_ws %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> xlab
    y_axis_ws %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> ylab
    color_by_wd  %>% str_replace_all("_u_00b0", " [\u00b0]")%>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("wd", " WD") -> zlab
    
    int_data_2 %>% 
      ggplot(aes(x = x,
                 y = y,
                 colour = z)) +
      geom_point(size = 1) +
      scale_colour_gradient(low = "lightblue", high = "darkblue") +
      labs(x = xlab,
           y = ylab,
           color = zlab,
           title = paste0("Mast Name: ", mast_name,"\n","WS-Sensors vs WS-Sensors at Different Heights(color-WD)")) +
      scale_x_continuous(limits=c(0,24),breaks=seq(0,24,1))+
      scale_y_continuous(limits=c(0,24),breaks=seq(0,24,1))+
      geom_vline(xintercept = seq(0,24,0.2), alpha = 0.05) +
      geom_vline(xintercept = seq(0,24,1), alpha = 0.1) +
      geom_hline(yintercept = seq(0,24,0.2), alpha = 0.05) +
      geom_hline(yintercept = seq(0,24,1), alpha = 0.1) +
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))  -> p
    
  }
  },error = function(e){
    print("scatter_plot2_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

lm_equation_sp_func <- function(xlm, ylm ,winddata_mean){
  print("lm_equation_sp_func")
  if(xlm == ylm){
    list(m = NA)
  } else {
    winddata_mean -> wdat_mean
    wdat_mean %>% 
      dplyr::select(xlm, ylm) %>% 
      drop_na() -> df_s_1_2
    
    setnames(df_s_1_2, c("x", "y"))
    
    m <- lm(y ~ x, df_s_1_2); 
    m$coefficients[2] %>%  round(4) %>% as.character() -> m1
    (cor(df_s_1_2$x,df_s_1_2$y,use = "na.or.complete")^2) %>% round(4) -> rr
    list(m = m1,r2 = rr) -> lmeq 
    return(lmeq) 
  }
}

no_data_plot <- function() {
  ggplot() +
    theme_void() +
    geom_text(aes(0,0),
              label = "No data",
              size = 10) -> no_data
}


scatter_plot3_func <- function(x_axis_ws,y_axis_ws,winddata_mean,mast_name1){
  tryCatch({
  print("scatter_plot3_func")
  if(x_axis_ws == y_axis_ws){
    ggplot() +
      labs(title = "Both the selected sensors are same")
  } else {
    winddata_mean -> wdat_mean
    wdat_mean %>% 
      dplyr::select(c(x_axis_ws,y_axis_ws,date_time)) %>%
      drop_na()  -> int_data_3  
    
    setnames(int_data_3, c('x','y','z'))
    
    x_axis_ws %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> xlab
    y_axis_ws %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> ylab
    int_data_3 %>% 
      mutate(z = as.POSIXct(z,origin = '1900-01-01')) %>% 
      mutate(hour = hour(z) ) %>% 
      ggplot(aes(x = x,
                 y = y,
                 colour = hour)) +
      geom_point(size = 1) +
      scale_colour_gradient(low = "lightblue", high = "darkblue") +
      labs(x = xlab,
           y = ylab,
           color = 'Hour',
           title = paste0("Mast Name: ", mast_name1,"\n","WS Sensor vs WS Sensors at Different Heights(color-Hour)")) +
      scale_x_continuous(limits=c(0,24),breaks=seq(0,24,1))+
      scale_y_continuous(limits=c(0,24),breaks=seq(0,24,1))+
      geom_vline(xintercept = seq(0,24,0.2), alpha = 0.05) +
      geom_vline(xintercept = seq(0,24,1), alpha = 0.1) +
      geom_hline(yintercept = seq(0,24,0.2), alpha = 0.05) +
      geom_hline(yintercept = seq(0,24,1), alpha = 0.1) +
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))  -> p
    
  }
  },error = function(e){
    print("scatter_plot3_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

scatter_plot4_func <- function(x,y,z,fil,winddata_mean,mast_name1){
  tryCatch({
  print("scatter_plot4_func")
  winddata_mean -> wdat_mean
  wdat_mean %>% 
    rename("var1" = x) -> wdat1
  x %>% str_replace_all("_u_00b0", " [\u00b0]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("wd", " WD") -> xlab
  y %>% str_replace_all("_u_00b0", " [\u00b0]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("wd", " WD") -> ylab
  z %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> zlab
  cv_num <- function(x){
    print("cv_num")
    round(x/.05)*.05
  }
  
  "colorpalwind.rds" %>% 
    readRDS() -> colorpalwind
  
  tibble(x = 1:27,
         y = colorpalwind %>% unique()) -> lp
  
  lp %>% 
    mutate(y1 = y %>% lead()) -> lp1
  
  colpalpicker <- function(x,y){
    print("colpalpicker")
    colfunc<-colorRampPalette(c(x,y))
    colfunc(6)[1:5]
  }
  
  lp1 %>% 
    mutate(no = c(seq(3, 9, 0.25), 9.5, 10)) %>%
    slice(-c(26, 27)) %>% 
    mutate(pal = pmap(list(y,y1), colpalpicker)) -> color_pal_ws
  
  
  lp %>% 
    mutate(y1 = y %>% lead()) %>% 
    mutate(pal = pmap(list(y,y1), colpalpicker)) -> colorpal1
  
  color_pal_ws %>% 
    pull(pal) -> colorpallist
  
  
  c(colorpallist[1] %>% unlist(), colorpallist[2]%>% unlist(),
    colorpallist[3] %>% unlist(), colorpallist[4]%>% unlist(),
    colorpallist[5] %>% unlist(), colorpallist[6]%>% unlist(),
    colorpallist[7] %>% unlist(), colorpallist[8]%>% unlist(),
    colorpallist[9] %>% unlist(), colorpallist[10]%>% unlist(),
    colorpallist[11] %>% unlist(), colorpallist[12]%>% unlist(),
    colorpallist[13] %>% unlist(), colorpallist[14]%>% unlist(),
    colorpallist[15] %>% unlist(), colorpallist[16]%>% unlist(),
    colorpallist[17] %>% unlist(), colorpallist[18]%>% unlist(),
    colorpallist[19] %>% unlist(), colorpallist[20]%>% unlist(),
    colorpallist[21] %>% unlist(), colorpallist[22]%>% unlist(),
    colorpallist[23] %>% unlist(), colorpallist[24]%>% unlist(),
    colorpallist[25] %>% unlist()) %>% unique() -> colorlist
  
  tibble(colorhex = colorlist) -> color_hex_grad
  
  color_hex_grad %>% 
    left_join(color_pal_ws %>% 
                dplyr::select(c(2, 4)) %>% 
                rename("colorhex" = "y"), by = "colorhex") -> c1
  
  tibble(no2 = c(seq(3, 9, 0.05), 0,0,0,0)) -> c2
  
  c1 %>%
    bind_cols(c2) %>% 
    slice(1:121) -> c3
  
  colpalpicker1 <- function(x,y){
    print("colpalpicker1")
    colfunc<-colorRampPalette(c(x,y))
    colfunc(11)[1:10]
  }
  
  
  tibble(y = c("#FF7CBA", "#D0D0D0", "#FFFFFF")) %>% 
    mutate(y1 = y %>% lead()) %>% 
    mutate(pal = pmap(list(y,y1), colpalpicker1)) -> ws_col_9_10
  
  ws_col_9_10 %>% 
    pull(pal) -> colorpallist1
  
  
  c(colorpallist1[1] %>% unlist(), colorpallist1[2]%>% unlist(),
    colorpallist1[3] %>% unlist()) %>% unique() -> colorlist_9_10
  
  tibble(colorhex = colorlist_9_10) -> color_hex_grad_9_10
  
  color_hex_grad_9_10 %>% 
    slice(-1) %>% 
    mutate(no = NA) %>% 
    mutate(no2 = seq(9.05, 10, 0.05)) -> c4
  
  c3 %>% 
    bind_rows(c4) %>% 
    rename("val" = "no2") %>% 
    dplyr::select(val, colorhex)-> color_hex_ws
  
  wdat_mean %>% 
    dplyr::select(c(x,y,z)) -> dat_sp4
  
  if(x == y){
    
    setnames(dat_sp4, c("x", "z"))
    dat_sp4 %>% 
      dplyr::select(x,z) %>% 
      filter(z >= fil) %>% 
      mutate(x11 = z %>% as.numeric() %>% cv_num()) %>% 
      rename("val" = "x11") %>% 
      left_join(color_hex_ws, by = "val") %>% 
      mutate(colorhex = if_else(val < 3, "#79306F", colorhex)) %>% 
      mutate(colorhex = if_else(val > 10, "#FFFFFF", colorhex)) %>%
      drop_na()-> ddreq
    
    ddreq %>% 
      ggplot(aes(x = x,
                 y = x)) +
      geom_point(colour = ddreq$colorhex,size = 1) +
      labs(x = xlab,
           y = ylab,
           title = paste0("Mast Name: ", mast_name1,"\n","WD Sensor vs WD Sensor (color-WS)")) +
      scale_y_continuous(minor_breaks = seq(0,360,5), breaks = seq(0,360,45)) +
      scale_x_continuous(minor_breaks = seq(0,360,5), breaks = seq(0,360,45)) +
      geom_vline(xintercept = seq(0,360,5), alpha = 0.05) +
      geom_vline(xintercept = seq(0,360,45), alpha = 0.1) +
      geom_hline(yintercept = seq(0,360,5), alpha = 0.05) +
      geom_hline(yintercept = seq(0,360,45), alpha = 0.1) +
      expand_limits(x = 0, y = 0) +
      labs(color = paste(zlab)) +
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05)
      ) 
    
  } else {
    
    setnames(dat_sp4, c("x", "y", "z"))
    
    dat_sp4 %>% 
      filter(z >= fil) %>% 
      mutate(x11 = z %>% as.numeric() %>% cv_num()) %>% 
      rename("val" = "x11") %>% 
      left_join(color_hex_ws, by = "val") %>% 
      mutate(colorhex = if_else(val < 3, "#79306F", colorhex)) %>% 
      mutate(colorhex = if_else(val > 10, "#FFFFFF", colorhex)) %>%
      drop_na() -> ddreq1
    ddreq1 %>% 
      ggplot(aes(x = x,
                 y = y)) +
      geom_point(color=ddreq1$colorhex,size = 1) +
      labs(x = xlab,
           y = ylab,
           title = paste0("Mast Name: ", mast_name1)) +
      scale_y_continuous(minor_breaks = seq(0,360,5), breaks = seq(0,360,45)) +
      scale_x_continuous(minor_breaks = seq(0,360,5), breaks = seq(0,360,45)) +
      geom_vline(xintercept = seq(0,360,5), alpha = 0.05) +
      geom_vline(xintercept = seq(0,360,45), alpha = 0.1) +
      geom_hline(yintercept = seq(0,360,5), alpha = 0.05) +
      geom_hline(yintercept = seq(0,360,45), alpha = 0.1) +
      expand_limits(x = 0, y = 0) +
      labs(color = paste(ddreq1$colorhex)) +
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05)
      )
    
  }
  },error = function(e){
    print("scatter_plot4_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}

scatter_plot5_func <- function(x,y,winddata_mean,mast_name1) {
  tryCatch({
  print("scatter_plot5_func")
  winddata_mean -> wdat
  wdat %>% 
    dplyr::select(c(x,y,date_time)) %>% 
    drop_na()  -> int_data_sp6  
  max(int_data_sp6[1]) %>% round() %>% as.numeric() -> xli
  max(int_data_sp6[2]) %>% round() %>% as.numeric()-> maxval
  min(int_data_sp6[1]) %>% round() %>% as.numeric()-> xlims
  min(int_data_sp6[2]) %>% round()%>% as.numeric() -> minval
  
  if(maxval-minval < 50){
    maxval1 <- 1.5
    brk1 <- 50
  }else{
    maxval1 <- maxval
    brk1 <- 1
  }
  
  if(minval < 1.5){
    minval1 <- 1.5
    brk2 <- 0.1
  }else{
    minval1 <- minval
    brk2 <- 0.5
  }
  
  setnames(int_data_sp6, c('x','y','z') )
  x %>% str_replace_all("_u_00b0_c", " [\u00b0C]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("t", "T")-> tname1
  
  y %>% str_replace_all("_mbar", " [mbar]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("p", "P") ->pname1
  int_data_sp6 %>% 
    mutate(z = as.POSIXct(z,origin = '1900-01-01')) %>% 
    mutate(hour = hour(z) ) %>% 
    ggplot(aes(x = x,
               y = y,
               colour = hour)) +
    geom_point(size = 1) +
    scale_colour_gradient(low = "lightblue", high = "darkblue") +
    scale_x_continuous(limits = c(xlims,xli), breaks = seq(xlims,xli,2)) +
    labs(x = tname1,
         y = pname1,
         color = 'Hour',title = paste0("Mast Name: ", mast_name1,"\n","Pressure vs Temperature(color-Hour)")) +
    theme(legend.position = "bottom",
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
          panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))  -> p
  },error = function(e){
    print("scatter_plot5_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

scatter_plot6_func <- function(wd,ws1,ws2, winddata_mean,mast_name1,ws_slide_sp) {
  tryCatch({
  print("scatter_plot6_func")
  wd %>% str_replace_all("_u_00b0", " [\u00b0]")%>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("wd", " WD") -> xlab
  paste0(ws1, "/", ws2) %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> ylab
  
  paste0(wd,"_vs_",ws1, "-",ws2 ) %>% str_replace("/", "-") -> pname
  
  if(ws1 ==ws2){
    ggplot() +
      labs(title = "Same WS sensors selected")
  } else {
    
    winddata_mean %>% 
      rename("ws_rat1" = ws1,
             "ws_rat2" = ws2,
             "wd" = wd) %>% 
      filter(ws_rat1 >= ws_slide_sp, ws_rat2 >= ws_slide_sp) %>% 
      mutate(ratio = (ws_rat1/ws_rat2) %>% round(2)) %>% 
      ggplot(aes_string(x = "wd",
                        y = "ratio")) +
      geom_point(size = 1) +
      ylim(c(0,2)) +
      scale_x_continuous(minor_breaks = seq(0,360,5), breaks = seq(0,360,45)) +
      geom_vline(xintercept = seq(0,360,5), alpha = 0.05) +
      geom_vline(xintercept = seq(0,360,45), alpha = 0.1) +
      geom_hline(yintercept = seq(0,360,5), alpha = 0.05) +
      geom_hline(yintercept = seq(0,360,45), alpha = 0.1) +
      expand_limits(x = 0, y = 0)+
      labs(x = xlab,
           y = ylab, 
           title = paste0("Mast Name: ", mast_name1,"\n","Ratio of Parallel WS Sensors vs WD Sensor")) +
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))-> p
    
  }
  },error = function(e){
    print("scatter_plot6_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
}


findbin <- function(x,n){
  print("findbin")
  v <- seq(0,360, by = 360/n) - (360/(2*n))
  v[1] <- 0
  v[n+2] <- 360
  findInterval(x,v,rightmost.closed = TRUE) -> result
  result[result == (n+1)] <- 1
  return(result)
}

wrb1 <- function(n){
  print("wrb1")
  (seq(0,360, by = 360/n) - (360/(2*n))) %>% 
    enframe() %>% 
    rename(lb = value) %>% 
    mutate(ub = lb %>% lead() ) %>% 
    mutate(lb = lb)  %>% return()
}

wrb2 <- function(n){
  print("wrb2")
  n %>% 
    wrb1() %>% 
    mutate(lb = (lb + 360) %% 360) %>% 
    mutate(ub = ifelse(is.na(ub),360/(2*n),ub)) %>% 
    mutate(bin_label = paste0(lb,"-",ub)) %>% 
    return()
}

windrose1 <- function(x,df,mast_name1,n,nrow_winddata){
  tryCatch({
  print("windrose1")
  if(n < 48){
    xsize = 20
  } else if(n < 72) {
    xsize = 13
  } else {
    xsize = 10
  }
  
  df %>% 
    dplyr::select(x) %>% 
    drop_na() %>% 
    mutate_at(x, list(ints = ~as.vector(findbin(.,n)))) %>% 
    left_join(wrb2(n),by = c("ints"= "name")) %>% 
    group_by(bin_label, .drop = FALSE) %>% 
    summarise(occ = n(), .groups = 'drop') %>% 
    mutate(per=((occ/nrow_winddata)*100) %>% round(2)) %>% 
    ungroup() %>% 
    rename(wd = bin_label) -> kl1
  
  if(nrow(kl1) > 1){
    kl1 %>%   
      mutate(s = wd) %>% 
      separate(s, into = c("a", 'b'), sep = "-") %>% 
      mutate(b = b %>% as.numeric()) %>% 
      mutate(wd = wd %>% factor() %>% fct_reorder(b)) %>% 
      dplyr::select(-c("a", "b")) %>% 
      ggplot(aes(x = wd,
                 y = per, 
                 fill = per,
                 tooltip = per %>% round(1) %>% paste0("%"),
                 data_id = per)) + 
      geom_bar(stat="identity") + 
      geom_bar_interactive(stat="identity") +
      coord_polar(start = -(360/(2*n))*pi/180) +
      scale_y_continuous(breaks = seq(0,100,10)) +
      scale_fill_gradient(low = "lightblue", high = "darkblue") +
      labs(x = '',
           y = '',
           title = paste("Mast Name: ", mast_name1),
           fill = "Percentage") +
      theme(axis.title.x = element_blank(),
            axis.text.x = element_text(size = xsize),legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05),
            legend.text = element_text(size = 15),
            legend.title = element_text(size = 28)) +
      scale_x_discrete(labels = paste0(seq(0,360,by = 360/n), "\u00b0"))-> wr
  } else {
    ggplot() +
      labs(title = "No data")  -> wr
  }
  
  
  girafe(ggobj = wr,
         width_svg = 25,
         height_svg = 18) %>%
    girafe_options(opts_zoom(max = 4))
  },error = function(e){
    print("windrose1 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

windrose2 <- function(x,df,mast_name1,n,nrow_winddata){
  tryCatch({
  print("windrose2")
  df %>% 
    dplyr::select(c("date_time",x)) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    drop_na() %>% 
    mutate_at(x, list(ints = ~as.vector(findbin(.,n)))) %>% 
    left_join(wrb2(n),by = c("ints"= "name")) %>% 
    group_by(bin_label, month) %>% 
    summarise(occ = n(), .groups = 'drop') %>% 
    mutate(per=((occ/nrow_winddata)*100) %>% round(2)) %>% 
    ungroup() %>% 
    rename(wd = bin_label) -> kl1
  
  if(nrow(kl1) > 1) {
    kl1 %>%   
      mutate(s = wd) %>% 
      separate(s, into = c("a", 'b'), sep = "-") %>% 
      mutate(b = b %>% as.numeric()) %>% 
      mutate(wd = wd %>% factor() %>% fct_reorder(b)) %>% 
      dplyr::select(-c("a", "b")) %>% 
      ggplot(aes(x = wd,
                 y = per, 
                 fill = per,
                 tooltip = per %>% round(1) %>% paste0("%"),
                 data_id = per)) + 
      geom_bar(stat="identity") + 
      geom_bar_interactive(stat="identity") +
      coord_polar(start = -(360/(2*n))*pi/180) +
      scale_y_continuous(breaks = seq(0,100,10)) +
      scale_fill_gradient(low = "lightblue", high = "darkblue") +
      facet_wrap(~month, ncol = 4) +
      labs(x = '',
           y = '',
           title = paste("Mast Name: ", mast_name1), fill = "Percentage") +
      theme(axis.title.x = element_blank(),
            axis.text.x = element_text(size = 10),legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05),
            legend.text = element_text(size = 15),
            legend.title = element_text(size = 25)) +
      scale_x_discrete(labels = paste0(seq(0,360,by = 360/n), "\u00b0"))-> wr
  } else {
    ggplot() +
      labs(title = "No data") -> wr
  }
  
  girafe(ggobj = wr,
         width_svg = 12,
         height_svg = 10) %>%
    girafe_options(opts_zoom(max = 8))
  },error = function(e){
    print("windrose2 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

windrose3 <- function(x,df,mast_name1,n,nrow_winddata){
  tryCatch({
  print("windrose3")
  df %>% 
    dplyr::select(c("date_time",x)) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    drop_na() %>% 
    mutate_at(x, list(ints = ~as.vector(findbin(.,n)))) %>% 
    left_join(wrb2(n),by = c("ints"= "name")) %>% 
    group_by(bin_label, month) %>% 
    summarise(occ = n(), .groups = 'drop') %>% 
    mutate(per=((occ/nrow_winddata)*100) %>% round(2)) %>% 
    ungroup() %>% 
    rename(wd = bin_label) -> kl1
  
  if(nrow(kl1) > 1){
    kl1 %>%   
      mutate(s = wd) %>% 
      separate(s, into = c("a", 'b'), sep = "-") %>% 
      mutate(b = b %>% as.numeric()) %>% 
      mutate(wd = wd %>% factor() %>% fct_reorder(b)) %>% 
      dplyr::select(-c("a", "b")) %>% 
      ggplot(aes(x = wd,
                 y = per, 
                 fill = per,
                 tooltip = per %>% round(1) %>% paste0("%"),
                 data_id = per)) + 
      geom_bar(stat="identity") + 
      geom_bar_interactive(stat="identity") +
      coord_polar(start = -(360/(2*n))*pi/180) +
      scale_y_continuous(breaks = seq(0,100,10)) +
      scale_fill_gradient(low = "lightblue", high = "darkblue") +
      facet_wrap(~month, ncol = 4) +
      labs(x = '',
           y = '',
           title = paste("Mast Name: ", mast_name1,"\n","Wind Rose Montly Plot "
                         %>% str_replace_all("_u_00b0", " [\u00b0]")%>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("wd", " WD")),
           fill = "Percentage") +
      theme(axis.title.x = element_blank(),
            axis.text.x = element_text(size = 10),legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05),
            legend.text = element_text(size = 16),
            legend.title = element_text(size = 25)) -> wr
  } else {
    ggplot() +
      labs(title = "No Data") -> wr
  }
  
  girafe(ggobj = wr) %>%
    girafe_options(opts_zoom(max = 4))
  },error = function(e){
    print("windrose3 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

windrose4 <- function(x,y,winddata_mean,mast_name1,n){
  tryCatch({
  print("windrose4")
  winddata_mean %>%
    rename("v1" = x) -> wdat1
  wdat1 %>% rename("v2"=y)->wdat2
  wdat2 %>% 
    dplyr::select(v1,v2) %>%
    mutate_at("v2", list(ints = ~as.vector(findbin(.,n)))) %>%
    left_join(wrb2(n),by = c("ints"= "name")) %>% 
    drop_na() -> wdp11
  
  if(nrow(wdp11) > 1){
    wdp11 %>% dplyr::select(bin_label) %>% group_by(bin_label) %>% unique() -> wdca
    nrow(wdca)->nwdca
    
    wsre1 <- data.frame(matrix(nrow = nwdca, ncol = 4))
    colnames(wsre1) <- c("i", "wd_value","sum","Avg")
    for(i in 1:nwdca)
    {
      wdp11 %>%
        dplyr::select(bin_label,v1) %>%
        group_by(bin_label, .drop = FALSE) %>%
        summarise(Avg = v1 %>% mean(na.rm = T), .groups = 'drop') -> asc2
    }
    
    asc2 %>%
      mutate(s = bin_label) %>% 
      separate(s, into = c("a", 'b'), sep = "-") %>% 
      mutate(b = b %>% as.numeric()) %>% 
      mutate(bin_label = bin_label %>% factor() %>% fct_reorder(b)) %>% 
      dplyr::select(-c("a", "b")) %>% 
      ggplot(aes(x = bin_label,
                 y = Avg,
                 fill = Avg,
                 tooltip = Avg %>% round(1) %>% paste0("%"),
                 data_id = Avg)) +
      geom_bar(stat="identity") +
      geom_bar_interactive(stat="identity") +
      coord_polar(start = -(360/(2*n))*pi/180) +
      scale_fill_gradient(low = "lightblue", high = "darkblue") +
      labs(x = '',
           y = '',
           title = paste("Mast Name: ", mast_name1),
           fill = "Percentage") +
      theme(axis.title.x = element_blank(),
            axis.text.x = element_text(size = 10),legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05),
            legend.text = element_text(size = 16),
            legend.title = element_text(size = 25)) +
      scale_x_discrete(labels = paste0(seq(0,360,by = 360/n), "\u00b0")) -> wr
  } else {
    ggplot() +
      labs(title = "No Data") -> wr
  }
  
  girafe(ggobj = wr,
         width_svg = 15,
         height_svg = 12) %>%
    girafe_options(opts_zoom(max = 4))
  },error = function(e){
    print("windrose4 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}

windrose5 <- function(x,y,winddata_mean,mast_name1){
  tryCatch({
  print("windrose5")
  winddata_mean %>%
    rename("v1" = x) -> wdat1
  wdat1 %>% rename("v2"=y)-> wdat2
  wdat2 %>% 
    dplyr::select(v1,v2) %>%
    mutate(y1 = case_when(v2   > 0 & v2   <= 11.25 ~ '348.75-11.25_1' ,
                          v2   > 11.25 & v2   <= 33.75 ~ "11.25-33.75_2",
                          v2   > 33.75 & v2   <= 56.25 ~ "33.75-56.25_3",
                          v2   > 56.25 & v2   <= 78.75 ~ "56.25-78.75_4",
                          v2   > 78.75 & v2   <= 101.25 ~ "78.75-101.25_5",
                          v2   > 101.25 & v2   <= 123.75 ~ "101.25-123.75_6",
                          v2   > 123.75 & v2   <= 146.25 ~ "123.75-146.25_7",
                          v2   > 146.25 & v2   <= 168.75 ~ "146.25-168.75_8",
                          v2   > 168.75 & v2   <= 191.25 ~ "168.75-191.25_9",
                          v2   > 191.25 & v2   <= 213.75 ~ "191.25-213.75_10",
                          v2   > 213.75 & v2   <= 236.25 ~ "213.75-236.25_11",
                          v2   > 236.25 & v2   <= 258.75 ~ "236.25-258.75_12",
                          v2   > 258.75 & v2   <= 281.25 ~ "258.75-281.25_13",
                          v2   > 281.25 & v2   <= 303.75 ~ "281.25-303.75_14",
                          v2   > 303.75 & v2   <= 326.25 ~ "303.75-326.25_15",
                          v2   > 326.25 & v2   <= 348.75 ~ "326.25-348.75_16",
                          v2   > 348.75 & v2   <= 360 ~ '348.75-11.25_1'))  %>%
    drop_na() -> wdp11
  
  if(nrow(wdp11) > 1){
    wdp11 %>% dplyr::select(y1) %>% group_by(y1) %>% unique() ->wdca
    nrow(wdca)->nwdca
    
    wsre1 <- data.frame(matrix(nrow = nwdca, ncol = 4))
    colnames(wsre1) <- c("i", "wd_value","sum","Avg")
    for(i in 1:nwdca)
    {
      wdp11 %>%
        dplyr::select(y1,v1) %>%
        group_by(y1) %>% 
        summarise(Avg = v1 %>% mean(), .groups = 'drop') -> asc2
    }
    
    asc2 %>%
      bind_rows(tibble(y1 =  c("348.75-11.25_1","11.25-33.75_2","33.75-56.25_3","56.25-78.75_4", "78.75-101.25_5","101.25-123.75_6",
                               "123.75-146.25_7", "146.25-168.75_8", "168.75-191.25_9","191.25-213.75_10",
                               "213.75-236.25_11", "236.25-258.75_12", "258.75-281.25_13", "281.25-303.75_14",
                               "303.75-326.25_15", "326.25-348.75_16")) %>% mutate(Avg = 0)) %>%
      ggplot(aes(x = y1 %>% factor(levels = c("348.75-11.25_1","11.25-33.75_2","33.75-56.25_3","56.25-78.75_4", "78.75-101.25_5","101.25-123.75_6",
                                              "123.75-146.25_7", "146.25-168.75_8", "168.75-191.25_9","191.25-213.75_10",
                                              "213.75-236.25_11", "236.25-258.75_12", "258.75-281.25_13", "281.25-303.75_14",
                                              "303.75-326.25_15", "326.25-348.75_16")),
                 y = Avg %>% round(1),
                 fill = Avg,
                 tooltip = Avg %>% round(1) %>% paste0("%"),
                 data_id = Avg)) +
      geom_bar(stat="identity") +geom_bar_interactive(stat="identity")+
      
      coord_polar(start = -0.2) +
      scale_fill_gradient(low = "lightblue", high = "darkblue") +
      labs(x = '',
           y = '',
           title = paste("Mast Name: ", mast_name1),
           fill = "Average Wind Speed") +
      theme(axis.title.x = element_blank(),
            axis.text.x = element_text(size = 10),
            legend.position = "none",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05),
            legend.text = element_text(size = 16),
            legend.title = element_text(size = 25))+
      scale_x_discrete(labels = paste0(c(0.0,22.5,45,67.5, 90,112.5,
                                         135, 157.5, 180,202.5,
                                         225, 247.5, 270, 292.5,
                                         315, 337.5), "\u00b0"))-> wr4
  } else {
    ggplot() +
      labs(title = "No Data") -> wr4
  }
  
  girafe(ggobj = wr4, 
         width_svg = 15, 
         height_svg = 12) %>%
    girafe_options(opts_zoom(max = 4))
  },error = function(e){
    print("windrose5 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

find_turb <- function(x){
  print("find_turb")
  regexp <- "[[:digit:]]+"
  tibble(m = x) %>% 
    mutate(l1 = m %>% str_detect("ws")) %>% 
    filter( l1== T) %>% 
    mutate(l2 = m %>% str_detect("turb")) %>% 
    filter( l2== T) %>% 
    mutate(dig = m %>% str_extract(regexp) %>% as.numeric()) %>% 
    mutate(l3 = m %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_ne_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_")) %>% 
    filter(l3 == F) %>% 
    arrange(desc(dig)) %>% 
    slice(1) %>% 
    dplyr::select(m) %>% 
    pull() -> turbcols
}

freq_dist1_fun <- function(x,winddata_mean,mast_name1, bin_width){
  tryCatch({
  print("freq_dist1_fun")
  winddata_mean -> wdat_1
  wdat_1 %>% 
    rename("var1" = x) ->wdat4
  wdat4 %>% 
    dplyr::select(var1) %>% 
    filter(var1 > 0) %>% 
    drop_na() -> fdn
  
  fit_w  <- fitdist(fdn$var1, "weibull")
  fit_w$estimate[1] %>% round(1)->w_1
  fit_w$estimate[2] %>% round(1)->w_2
  xwei <- rweibull(fdn$var1, shape = fit_w$estimate[1], scale = fit_w$estimate[2])
  xwei %>% as.data.frame() ->xwei
  xwei %>% filter(xwei[1]>0.3) ->xwei
  xwei$. %>% as.numeric() ->xwei
  den1 <- density(xwei)
  datwe <- data.frame(x = den1$x, y = den1$y)
  datwe <- datwe  %>% filter(x> 0)
  fit.params <- fitdistr(xwei, "weibull",lower = c(0, 0))
  unique(fdn$var1) ->fdn1
  bin <- 1 + (3.322*log10(length(fdn1)))
  nrow(fdn)->Ntotcount
  bin <- 1 + (3.322*log10(Ntotcount)) 
  max(fdn$var1)->max1
  max1/bin -> binsize
  bin_width 
  max(fdn$var1)->max1
  min(fdn$var1)->min1
  Number_of_bins <- (max1-min1)/bin_width
  bin1 <- sqrt(Ntotcount)
  binwidth1 <- (max1-min1)/as.numeric(bin1)
  sd(fdn$var1, na.rm = FALSE)->std
  `^`(Ntotcount,(-1/3))->std1
  3.49*std*std1 ->binwidth3
  bw <- 2 * IQR(fdn$var1) / length(fdn$var1)^(1/3)
  numberofbins = ((max1-min1)/ bw )
  bw <- 2 * IQR(xwei / length(xwei)^(1/3))
  numberofbins = ((max1-min1)/ bw )
  max(xwei)->max11
  min(xwei)->min11
  Number_of_bins1 <- (max11-min11)/ bin_width
  
  x %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") ->xpp
  
  ggplot() +
    geom_histogram(data = as.data.frame(xwei),
                   aes(x=xwei, (y=..density..)),bins=  Number_of_bins1 ,fill = "brown", col = "black",binwidth = bin_width)+
    geom_line(aes(x=datwe$x, y=dweibull(datwe$x,fit.params$estimate["shape"], 
                                        fit.params$estimate["scale"])), color="black", size = 1) + 
    labs(x=xpp, y = "Density",title = paste0("Mast Name: ", mast_name1,"\n","Primary WS Sensor Frequency Distribution","\n","Weibull distribution:k =",w_1,","," A = ",w_2))+
    scale_color_manual(name = "",
                       values = c("brown", "black"),
                       labels = c("Actual Data", "Weibull Distribution"))+
    scale_x_continuous(breaks=seq(0, 25, 1))+
    geom_vline(xintercept = seq(0,24,0.2), alpha = 0.05) +
    geom_vline(xintercept = seq(0,24,1), alpha = 0.1) +
    theme(legend.position = "bottom",
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
          panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))-> p
  
  p %>% ggplotly() %>% toWebGL()
  },error = function(e){
    print("freq_dist1_fun failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}

freq_dist234_fun <- function(x,winddata_mean,mast_name1) {
  tryCatch({
  print("freq_dist234_fun")
  winddata_mean %>% 
    mutate(timestamp=ymd_hms(date_time)) %>% 
    mutate(year = timestamp %>% year()) %>% 
    mutate(month = timestamp %>% month())-> wdat1
  wdat1 %>% 
    rename("var1" = x)->wdat1
  
  wdat1 %>% 
    dplyr::select("month") %>% group_by(month) %>% unique() ->yr_1
  
  nrow(yr_1) -> rr
  wdat1 %>% 
    dplyr::select("var1") %>% filter(var1 !=9999) %>% unique() ->mo
  mo %>% round(0) %>%  unique()->mo11
  nrow(mo11) ->mo1
  
  remo1 <- data.frame(matrix(nrow = mo1, ncol = 5))
  colnames(remo1) <- c("i", "month","count","Temp values","per")
  beta<-data.frame(matrix(NA, nrow = mo1, ncol = 1))[-1]
  for(i in 1:rr)
  {
    for(j in 1:mo1)
    {
      wdat1  %>% dplyr::select("month","var1") %>% filter(month %>% as.numeric() == yr_1[i,1] %>% as.numeric()) -> r
      r  %>% dplyr::select(var1) -> r1
      r1 %>% round(0) -> r2 
      r2 %>% filter( r2$var1 == mo11$var1[j]) ->si
      nrow(r) %>% as.numeric() ->roo
      nrow(si) %>% as.numeric() -> si1
      ((si1/roo)*100) %>% round(0)  -> per
      remo1[j, 1] <- j
      remo1[j, 2] <- yr_1[i,1] %>% as.numeric()
      remo1[j, 3] <- si1
      remo1[j, 4] <- mo11$var1[j]
      remo1[j, 5] <- per
    }
    beta <- rbind(beta, remo1)
  }
  colnames(beta) <- make.names(colnames(beta), unique = TRUE)
  beta %>% as.data.frame() %>% clean_names() ->beta2
  remo <- data.frame(matrix(nrow = mo1, ncol = 5))
  remo %>% mutate( Line_size = "overall") -> remo
  colnames(remo) <- c("i", "count","temp_values","per", "month","Line_size")
  
  for(i in 1:mo1)
  {
    wdat1 %>% dplyr::select("var1") -> rd1
    rd1 %>% round(0) -> rd2 
    rd2 %>% filter( rd2$var1 == mo11$var1[i]) ->si
    nrow(rd1) %>% as.numeric() ->roo
    nrow(si) %>% as.numeric() -> si1
    ((si1/roo)*100) %>% round(0)  -> per
    remo[i, 1] <- i
    remo[i, 2] <- si1
    remo[i, 3] <- mo11$var1[i]
    remo[i, 4] <- per
  }
  
  rbind(beta2 %>% 
          dplyr::select(i, count, temp_values, per, month)%>% 
          mutate(Line_size = "Month"),remo) %>% as.data.frame()->m
  m[5][is.na(m[5])] <- as.character(m[6][is.na(m[5])])
  m %>% mutate(mon = month)->m
  m %>% arrange(mon) ->m
  m[5] <- replace(m[5],m[5]==1, "Jan")
  m[5] <- replace(m[5],m[5]==2, "Feb")
  m[5] <- replace(m[5],m[5]==3, "Mar")
  m[5] <- replace(m[5],m[5]==4, "Apr")
  m[5] <- replace(m[5],m[5]==5, "May")
  m[5] <- replace(m[5],m[5]==6, "Jun")
  m[5] <- replace(m[5],m[5]==7, "Jul")
  m[5] <- replace(m[5],m[5]==8, "Aug")
  m[5] <- replace(m[5],m[5]==9, "Sep")
  m[5] <- replace(m[5],m[5]==10, "Oct")
  m[5] <- replace(m[5],m[5]==11, "Nov")
  m[5] <- replace(m[5],m[5]==12, "Dec")
  m[6] <- replace(m[6],m[6]=="Month", 0.5)
  m[6] <- replace(m[6],m[6]=="overall",2)
  m %>% arrange(mon) ->m
  m %>% dplyr::select(month)  -> mmname
  factor(mmname$month,levels = c("Jan", "Feb", "Mar","Apr", "May", "Jun","Jul", "Aug", "Sep","Oct", "Nov", "Dec","overall")) -> Month
  
  
  x %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_u_00b0_c", " [\u00b0C]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") %>% str_replace_all ("t", "T") %>%   str_replace_all("mbar", " [mbar]") %>% str_replace_all ("p", "P")-> namex11
  m %>% 
    dplyr::select(-mon) %>% 
    ggplot(aes(x = temp_values,
               y= per,color= Month))+
    
    geom_line(aes(alpha =0.3),size=m$Line_size %>% as.numeric())+
    
    labs(x= namex11, y = "Frequency(%)",title = paste0("Mast Name: ", mast_name1,"\n","Frequency by Month of Year"))+
    scale_y_continuous(limits=c(0,100),breaks=seq(0,100,10))+
    scale_alpha(guide = 'none')+
    theme(legend.position = "bottom",
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
          panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))-> p
  
  p %>% ggplotly() %>% layout(legend = list(
    orientation = "h",
    x = 0,
    y = -0.2
  )) %>% toWebGL()
  },error = function(e){
    print("freq_dist234_fun failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
}

dinu1_fun <-  function(dri,winddata_mean,mast_name1){
  tryCatch({
  print("dinu1_fun")
  winddata_mean -> wdat_1
  wdat_1 %>% colnames() -> cn1
  wdat_1 %>%
    mutate(timestamp=ymd_hms(date_time)) %>% 
    mutate(year = timestamp %>% year()) %>% 
    mutate(month = timestamp %>% month()) %>% 
    mutate(date = timestamp %>% date()) %>%
    mutate(day = timestamp %>% day()) %>% 
    mutate(hour = timestamp %>% hour()) -> wdat1
  regexp <- "[[:digit:]]+"
  tibble(x = cn1) %>% 
    mutate(l1 = x %>% str_detect("ws|vws")) %>%
    filter(l1 == T) %>% 
    mutate(dig = x %>% str_extract(regexp) %>% as.numeric()) %>% 
    group_by(dig) %>% 
    mutate(count = n()) %>% 
    mutate(l2 = x %>% str_detect("_a_|_b_|_n_|_s_|_nw_|_se_")) %>% 
    filter(l2 == F | count ==1) %>% 
    mutate(l3 = x %>% str_detect("sd|min|max")) %>% 
    filter(l3 == F) %>% 
    pull(x) -> subsetcols
  min(wdat1$date)->mindate
  max(wdat1$date)->maxdate
  
  dri -> dtt
  
  format(strptime(dtt[1], format = "%Y-%m-%d")) -> sddt1
  format(strptime(dtt[2], format = "%Y-%m-%d")) -> eddt11
  
  sddt1 %>% as.Date() -> sddt11
  eddt11 %>% as.Date() -> eddt111
  
  if (isTRUE(sddt11 >=mindate & eddt111 <= maxdate)){
    wdat1 %>% 
      dplyr::select(date_time,hour,date,subsetcols) %>% 
      filter(date >= sddt11, date <= eddt111)-> subsetdat
    ncol(subsetdat) %>% as.numeric()  -> gathnum
    
    subsetdat %>% gather(key = "Sensors1", value = "Values", c(4:gathnum)) %>%  group_by(hour, Sensors1)%>%
      summarise(hourly_mean = mean(Values,trim=0, na.rm = TRUE), .groups = 'drop') -> Hourly
    
    Hourly %>% mutate(Sensors=Sensors1 %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS"))->Hourly
    ggplot(data = Hourly,aes(x = hour,
                             y = hourly_mean,
                             color = Sensors)) +
      geom_line(aes(group = Sensors)) + labs(y = "Mean Wind Speed (m/s)", 
                                             x = "Hour of Day", 
                                             title = paste0("Mast Name: ", mast_name1,"\n","Wind Speed Diurnal Variation"))+
      scale_x_continuous(breaks=seq(0, 23, 3))+
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05)) -> p
    
    p %>% ggplotly() %>% layout(legend = list(
      orientation = "h",
      x = 0,
      y = -0.2)) %>%  toWebGL()
    
  } else if(sddt11 < mindate | sddt11 > maxdate | sddt11 > mindate | sddt11 < maxdate  & is.na(eddt11)){
    ggplot() +
      labs(title = "Please choose the valid dates")
  }else{
    ggplot() +
      labs(title = "Please choose the valid dates")
  }
  },error = function(e){
    print("dinu1_fun failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

dinu2_fun <-  function(wdat,mast_name1){
  tryCatch({
  print("dinu2_fun")
  wdat
  compute_ratio_columns <- function(x,y){
    print("compute_ratio_columns")
    
    paste0(x,"/",y) -> z
    
    wdat %>% 
      rename("var1" = x,
             "var2" = y) %>% 
      mutate(z = (var1/var2) %>% round(2)) %>% 
      dplyr::select(z) -> newcol
    
    colnames(newcol) <- z
    
    wdat %>% bind_cols(newcol) -> wdat
  }
  regexp <- "[[:digit:]]+"
  wdat %>% colnames()-> cn1
  tibble(m = cn1) %>% 
    mutate(l1 = m %>% str_detect("ws")) %>%
    filter( l1== T) %>%
    mutate(l2 = m %>% str_detect("mean")) %>%
    filter( l2== T) %>%
    mutate(dig = m %>% str_extract(regexp) %>% as.numeric()) %>%
    mutate(l3 = m %>% str_detect("_a_|_b_|_n_|_s_|_nw_|_se_|_ne_|_sw_")) %>%
    filter(l3 == F) %>%
    arrange(desc(dig)) %>% 
    slice(1) %>% 
    pull(m) -> dinural_highest_sensor
  tibble(m = cn1) %>% 
    mutate(l1 = m %>% str_detect("ws")) %>%
    filter( l1== T) %>%
    mutate(l2 = m %>% str_detect("mean")) %>%
    filter( l2== T) %>%
    mutate(dig = m %>% str_extract(regexp) %>% as.numeric()) %>%
    mutate(l3 = m %>% str_detect("_a_|_b_|_n_|_s_|_nw_|_se_|_ne_|_sw_")) %>%
    filter(l3 == F) %>%
    arrange(desc(dig)) %>% 
    mutate(m1 = dinural_highest_sensor) %>% 
    dplyr::select(m,m1) %>% 
    slice(-1) %>% 
    mutate(di = pmap(list(m1,m),compute_ratio_columns)) 
  
  wdat %>% names() -> cn_d2
  tibble(x = cn_d2) %>% 
    mutate(l1 = x %>% str_detect("/")) %>% 
    filter( l1== T) %>% 
    mutate(l2 = x %>% str_detect("mean")) %>% 
    filter( l2== T) %>%  pull(x)->subsetcols1
  
  wdat %>% 
    mutate(timestamp=ymd_hms(date_time)) %>% 
    mutate(year = timestamp %>% year()) %>% 
    mutate(month = timestamp %>% month()) %>% 
    mutate(day = timestamp %>% day()) %>% 
    mutate(hour = timestamp %>% hour()) -> wdatm
  
  subsetcols1 %>% length()-> len
  if(len > 0){
    wdatm %>% 
      dplyr::select(date_time,hour, subsetcols1)  -> subsetdat1
    
    ncol(subsetdat1) %>% as.numeric()  -> gathnum1
    
    
    subsetdat1 %>% gather(key = "Sensors1", value = "Values", c(3:gathnum1)) %>%  group_by(hour, Sensors1)%>%
      summarise(hourly_mean = mean(Values,trim=0, na.rm = TRUE), .groups = 'drop') -> Hourly
    Hourly %>% mutate(Sensors=Sensors1 %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS"))->Hourly
    
    ggplot(data = Hourly,aes(x = hour,
                             y = hourly_mean,
                             color = Sensors)) +
      geom_line(aes(group = Sensors)) + labs(y="Ratio of WS Mean(m/s)", 
                                             x="Hour of Day", 
                                             title = paste0("Mast Name: ", mast_name1,"\n","Diurnal Variation- (WS Ratio of Sensors at Different Height)"))+
      scale_x_continuous(breaks=seq(0, 23, 3))+
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "white",
                                            color = "black",
                                            size = 1),
            panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
            panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05))->du2
    
    du2 %>% ggplotly() %>% layout(legend = list(
      orientation = "h",
      x = 0,
      y = -0.2
    )) %>%  toWebGL()
    
  }
  },error = function(e){
    print("dinu2_fun failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

histogram_plot_func <- function(x,y,winddata_mean,mast_name1,bin_width1,bin_width2){
  print("histogram_plot_func")
  xl <- x
  yl <- y
  
  winddata_mean -> wdat_1
  wdat_1 %>%
    rename("v1" = x) -> wdat1
  wdat1 %>% rename("v2"=y)->wdat2
  wdat2 %>% dplyr::select("v1","v2") -> am
  
  am %>%
    filter(v1 != 5005) %>%
    filter(v2 != 9999) %>%
    filter(!is.na(v2 ))  -> am1
  am1 %>% as.data.frame() -> am1
  bin_size <- 1
  bin_size1 <- 10
  xbins <- (max(am1$v1) - min(am1$v1))/bin_size
  ybins <- (max(am1$v2) - min(am1$v2))/bin_size1
  
  xname1 <- list(
    title = xl %>% str_replace_all("_m_s", " [m/s]") %>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS")
    
  )
  yname1 <- list(
    title = yl %>% str_replace_all("_u_00b0", " [\u00b0]")%>% str_replace_all("_", "") %>% str_replace_all("mean", " Mean") %>% str_replace_all ("wd", " WD"),
    autotick = F, tickmode = "array", tickvals = c(0,45,90,135,180,225,270,315,360)
    
    
  )
  
  Count <- with(am1, table(v1, v2))
  tval <- c(0,45,90,135,180,225,270,315,360) 
  ttxt <- rep("",length(tval))  
  ttxt[seq(0,360,5)] <- as.character(tval)[seq(0,360,5)] 
  
  p <- plot_ly(am1, x = ~v1, y = ~v2, z = ~ Count,xbins = list(2,bin_width1,50),nbinsy = bin_width2,nbinsx = bin_width1) %>%
    add_histogram2d() %>%
    layout(annotations =
             list(x = xl, y = yl, text = paste0(mast_name1,"- Histogram plot of Primary WS Sensor vs WD Sensor"),
                  showarrow = F, xref='paper', yref='paper',
                  xanchor='right', yanchor='auto', xshift=0, yshift=0,
                  font=list(size=15, color="black"))
    ) %>%
    layout(xaxis = xname1, yaxis = yname1)
  
  return(p)
  
  
}

shelter_plot_func <- function(x,y,winddata_shelter,ws_slide_shel_density,mast_name1){
  
  print("shelter_plot_func")
  winddata_shelter -> wdat_shel
  
  wdat_shel %>%
    dplyr::select(x,y) %>%
    round(2)  -> oo
  oo -> oo1
  colnames(oo1) <- c('wd','WS_ratio')
  plot_ly(data = oo1,
          r = ~WS_ratio,
          theta = ~wd,
          color = 'red',
          alpha = ws_slide_shel_density,
          mode = 'markers', type = 'scatterpolar') %>%
    layout(
      title = paste0(mast_name1,"- Sheltering Ratio - WS Sensors Ratio at Same Height"),
      margin = list(l = 100), yaxis=list(tickprefix=""),
      polar = list(
        angularaxis = list(
          tickfont = list(
            size = 8
          ),
          rotation = 90,
          direction = 'clockwise'
        )
      )
    )
}

annual_fun <- function(primary,winddata_mean,mast_name1){
  tryCatch({
  print("annual_fun")
  winddata_mean -> wdat_mean
  wdat_mean %>% 
    dplyr::select(c(primary, date_time)) %>% 
    drop_na() -> int_data
  
  nrow(int_data) -> ffma
  
  colnames(int_data) <- c('x','z')
  
  primary %>% str_replace_all("_m_s", " [m/s]") %>%
    str_replace_all("_", "") %>%
    str_replace_all("mean", " Mean") %>% str_replace_all ("ws", " WS") -> xlab
  
  int_data %>% 
    mutate(z = as.POSIXct(z,origin = '1900-01-01')) %>% 
    mutate(year = year(z) ) %>% 
    mutate(year = year %>% as.character()) %>%
    group_by(year) %>% 
    summarise(x=mean(x), .groups = 'drop') -> llll
  max(llll$x) -> li
  llll %>% 
    ggplot(aes(x = year,
               y = x)) +
    geom_col(aes(fill = year),width = 0.3)+
    scale_y_continuous(limits=c(0,li), breaks=seq(0,li,0.5))+
    theme(legend.position = "none") +
    labs(
      x = 'Year',
      y = xlab,title = paste0("Mast Name: ", mast_name1,"\n","Annual average of wind speed"))+
    theme(legend.position = "bottom",
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "#f1f1f1", size = 0.3),
          panel.grid.minor = element_line(color = "#f1f1f1", size = 0.05)) -> p
  p %>% ggplotly() %>% toWebGL()
  },error = function(e){
    print("annual_fun failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

get_predictions_from_models2 <- function(x,models){
  print("get_predictions_from_models2")
  f1 <- function(x_vec,model,n){
    print("f1")
    tibble(x = x_vec) %>% 
      tidypredict_to_column(model) 
  }
  
  f2 <- function(n){
    print("f2")
    x %>% 
      f1(models[[n]],n) 
  }
  
  f3 <- function(){
    print("f3")
    1:length(models) %>% 
      map(f2) 
  }
  
  f3()
}

get_nearest_height_val <- function(hts,sensor_hts){
  print("get_nearest_height_val")
  hts <- hts %>% as.numeric()
  sensor_hts %>% 
    enframe(value = "heights") %>% 
    mutate(heights = heights %>% as.numeric()) %>% 
    mutate(diff = (heights - hts) %>% abs()) %>% 
    arrange(diff, heights) %>% 
    slice(1) %>% 
    pull(heights) 
}

lookup_sensor_colname <- function(input.select_height, df){
  print("lookup_sensor_colname")
  if(is.na(input.select_height)){
    df %>% 
      filter(input_heights %>% is.na()) %>% 
      slice(1) %>% 
      pull(nearest_override_sensor_heights_colname)
  } else {
    df %>% 
      filter(input_heights == input.select_height) %>% 
      slice(1) %>% 
      pull(nearest_override_sensor_heights_colname)
  }
}

add_col_to_df <- function(n, df, col, mh, apha_col) {
  
  # print('add_col_to_df')
  varname <- paste("ws_pl", n,"m_s",sep="_" )
  if (is_empty(col)) {
    df[[varname]] <- NA
  }
  else if (is.na(col)) {
    df[[varname]] <- NA
  }
  else {
    df[[varname]] <- df[[col]] * (n/mh) ^ df[[apha_col]]
  }
  
  df %>% 
    select(all_of(varname))
}

add_col_to_df_log_law <- function(n, df, col, mh, z0_col) {
  # print("add_col_to_df_log_law")
  varname <- paste("ws_ll",n,"m_s",sep="_" )
  if (is_empty(col)) {
    df[[varname]] <- NA
  }
  else if (is.na(col)) {
    df[[varname]] <- NA
  }
  else {
    df[[varname]] <- df[[col]] * (log(n/df[[z0_col]])/ log(mh/df[[z0_col]]))
  }
  
  df %>% 
    select(all_of(varname))
}

get_max_height <- function(st){
  print("get_max_height")
  st %>% 
    pull(ht) %>% 
    max()
}

dropdown_checkbox_button <-
  function(label = "",
           status = c("default", "primary", "success", "info", "warning", "danger"),
           ...,
           width = NULL) {
    print("dropdown_checkbox_button")
    status <- match.arg(status)
    html_ul <- list(
      class = "dropdown-menu",
      style = if (!is.null(width))
        paste0("width: ", validateCssUnit(width), ";"),
      lapply(
        X = list(...),
        FUN = tags$li,
        style = "margin-left: 10px; margin-right: 10px;"
      )
    )
    html_button <- list(
      class = paste0("btn btn-", status, " dropdown-toggle"),
      type = "button",
      `data-toggle` = "dropdown"
    )
    html_button <- c(html_button, list(label))
    html_button <- c(html_button, list(tags$span(class = "caret")))
    tags$div(
      class = "dropdown",
      do.call(tags$button, html_button),
      do.call(tags$ul, html_ul),
      tags$script(
        "$('.dropdown-menu').click(function(e) {
      e.stopPropagation();
          });"
      )
    )
  }

create_summary_ts <- function(df){
  print("create_summary_ts")
  all_na <- function(x) any(!is.na(x))
  df %>%  
    select(ts,starts_with("ws_pl")) -> df1
  if(all_na(df1)) {
    df1 -> ts_summary_table
  } else {
    round(df1,6) -> ts_summary_table
  }
  
  ts_summary_table %>%
    ungroup()-> ts_dfff
  
  ts_dfff %>% 
    pivot_longer(-1) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T))
  
}

create_summary_const <- function(df){
  print("create_summary_const")
  df %>%  
    select(ts,starts_with("ws_pl"),
           starts_with("ws_ll")) %>%
    round(6) -> const_summary_table
  
  const_summary_table %>% 
    ungroup()-> const_dfff
  
  const_dfff %>% 
    # drop_na() %>%
    pivot_longer(-1) %>% 
    mutate(mul =ts * value) %>% 
    group_by(name) %>% 
    summarise(sum_mean= mul %>% sum(na.rm = TRUE),
              sum_ts= ts %>% sum(na.rm = TRUE), .groups = 'drop') %>% 
    mutate(mean_ws= sum_mean/sum_ts) %>% select(name,mean_ws) 
}

create_summary_month <- function(df, winddat){
  print("create_summary_month")
  df %>% 
    pivot_longer(1:ncol(df)) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T)) -> lldata
  
  winddat %>% 
    pivot_longer(1:ncol(winddat)) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T)) -> pldata
  
  lldata %>% 
    bind_rows(pldata)
}

create_summary_hour <- function(df, winddat){
  print("create_summary_hour")
  df %>% 
    pivot_longer(1:ncol(df)) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T)) -> lldata
  
  
  winddat %>% 
    pivot_longer(1:ncol(winddat)) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T)) -> pldata
  
  pldata %>% 
    bind_rows(lldata)
  
  
}

create_summary_month_hour <- function(df, winddat){
  print("create_summary_month_hour")
  df %>%  
    select(ts,starts_with("ws_ll")) %>%
    round(6) -> bymonthhour_summary_table
  
  bymonthhour_summary_table %>% 
    select(-starts_with("hour")) %>% 
    ungroup()-> bymothhour_dfff
  
  bymothhour_dfff %>% 
    drop_na() %>%
    pivot_longer(-1) %>% 
    mutate(mul =ts*value) %>% 
    group_by(name) %>% 
    summarise(sum_mean= mul %>% sum(na.rm = TRUE),
              sum_ts= ts %>% sum(na.rm = TRUE), .groups = 'drop') %>% 
    mutate(mean_ws= sum_mean/sum_ts) %>% select(name,mean_ws) -> lldata
  
  winddat %>% 
    pivot_longer(1:ncol(winddat)) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T)) -> pldata
  
  pldata 
  
}

create_summary_direction <- function(df, winddat){
  print("create_summary_direction")
  df %>%  
    select(ts,starts_with("ws_ll")) %>%
    round(6) -> bydirection_summary_table
  bydirection_summary_table %>% 
    select(-starts_with("direction")) %>% 
    ungroup()-> bydirection_dfff
  
  bydirection_dfff %>%
    drop_na() %>%
    pivot_longer(-1) %>% 
    mutate(mul =ts*value) %>% 
    group_by(name) %>%
    summarise(sum_mean= mul %>% sum(na.rm = TRUE),
              sum_ts= ts %>% sum(na.rm = TRUE), .groups = 'drop') %>% 
    mutate(mean_ws= sum_mean/sum_ts) %>% select(name,mean_ws) -> lldata
  
  winddat %>% 
    pivot_longer(1:ncol(winddat)) %>% 
    group_by(name) %>% 
    summarise(mean_ws = value %>% mean(na.rm = T)) -> pldata
  
  pldata 
  
}

create_master_summary_wd_direction <- function(df1,df2,df3,df4,df5,df6,heights,bymonth_master_filtered,
                                               byhour_master_filtered,
                                               bydirection_master_filtered,
                                               month_tsws,
                                               hour_tsws,
                                               monthhour_tsws,
                                               direction_tsws){
  print("create_master_summary_wd_direction")
  create_summary_ts(df1) %>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts
  
  create_summary_const(df2)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Constant") %>% 
    group_by(rowname) -> summary_const
  
  create_summary_month(df3, month_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Month") %>% group_by(rowname) ->month_data
  if(nrow(bymonth_master_filtered) == 0){
    month_data-> summary_bymonth
  }else{
    month_data %>% #-> summary_bymonth
      filter(rowname== "Power") -> summary_bymonth
  }
  
  create_summary_hour(df4, hour_tsws) %>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Hour") %>% group_by(rowname) ->hour_data
  if(nrow(byhour_master_filtered) == 0){
    hour_data-> summary_byhour
  }else{
    hour_data %>% #-> summary_byhour
      filter(rowname== "Power") -> summary_byhour
  }
  
  create_summary_month_hour(df5, monthhour_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Month Hour") %>% 
    group_by(rowname)-> summary_month_hour
  
  
  create_summary_direction(df6, direction_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Direction") ->direction_data
  if(nrow(bydirection_master_filtered) == 0){
    direction_data-> summary_bydirection
  }else{
    direction_data %>% #-> summary_bydirection
      filter(rowname== "Power") -> summary_bydirection
  }
  
  
  rbindlist(list(summary_ts,
                 summary_const,
                 summary_bymonth,
                 summary_byhour,
                 summary_month_hour,
                 summary_bydirection)) %>% 
    mutate(name = name %>% parse_number()) %>% 
    rename(Law= rowname, "Height[m]"= name, "Windspeed [m/s]"= mean_ws) %>% 
    dplyr::select(3,4,1,2) %>% 
    as_tibble()
  
}

create_master_summary_old <- function(df1,df2,df3,df4,df5,heights,
                                      bymonth_master_filtered,
                                      byhour_master_filtered,
                                      month_tsws,
                                      hour_tsws,
                                      monthhour_tsws){
  print("create_master_summary")
  create_summary_ts(df1)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts
  
  create_summary_const(df2)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Constant") %>% 
    group_by(rowname) -> summary_const
  
  
  create_summary_month(df3, month_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Month") %>% group_by(rowname) ->month_data
  if(nrow(bymonth_master_filtered) == 0){
    month_data-> summary_bymonth
  }else{
    month_data %>% 
      filter(rowname== "Power") -> summary_bymonth
  }
  
  create_summary_hour(df4, hour_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Hour") %>% group_by(rowname) ->hour_data
  if(nrow(byhour_master_filtered) == 0){
    hour_data-> summary_byhour
  }else{
    hour_data %>% 
      filter(rowname== "Power") -> summary_byhour
  }
  
  
  create_summary_ts(df5, monthhour_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Month Hour") %>% 
    group_by(rowname)-> summary_month_hour
  
  
  rbindlist(list(summary_ts,
                 summary_const,
                 summary_bymonth,
                 summary_byhour,
                 summary_month_hour)) %>% 
    mutate(name = name %>% parse_number()) %>% 
    rename(Law= rowname, "Height[m]"= name, "Windspeed [m/s]"= value) %>%
    dplyr::select(3,4,1,2) %>% 
    as_tibble()
  
}

create_master_summary <- function(df1,df2,df3,df4,df5,heights,
                                  bymonth_master_filtered,
                                  byhour_master_filtered,
                                  month_tsws,
                                  hour_tsws,
                                  monthhour_tsws){
  
  
  print("create_master_summary")
  create_summary_ts(df1)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts
  
  create_summary_const(df2)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Constant") %>% 
    group_by(rowname) -> summary_const
  
  
  create_summary_month(df3, month_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Month") %>% group_by(rowname) ->month_data
  if(nrow(bymonth_master_filtered) == 0){
    month_data-> summary_bymonth
  }else{
    month_data %>% #-> summary_bymonth
      filter(rowname== "Power") -> summary_bymonth
  }
  
  create_summary_hour(df4, hour_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Hour") %>% group_by(rowname) ->hour_data
  if(nrow(byhour_master_filtered) == 0){
    hour_data-> summary_byhour
  }else{
    hour_data %>% #-> summary_byhour
      filter(rowname== "Power") -> summary_byhour
  }
  
  
  create_summary_month_hour(df5, monthhour_tsws)%>% 
    mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
    mutate(Method = "Month Hour") %>% 
    group_by(rowname)-> summary_month_hour
  
  
  rbindlist(list(summary_ts,
                 summary_const,
                 summary_bymonth,
                 summary_byhour,
                 summary_month_hour)) %>% 
    mutate(name = name %>% parse_number()) %>% 
    rename(Law= rowname, "Height[m]"= name, "Windspeed [m/s]"= mean_ws) %>% 
    dplyr::select(3,4,1,2) %>% 
    as_tibble()
  
}

create_gt_table <- function(df,name){
  print("create_gt_table")
  df %>%  
    gt( rowname_col = "row",
        groupname_col = "group") %>% 
    tab_header(title = name) -> gt_table
}

column_sensor_rename <- function(sensor_name){
  print("column_sensor_rename")
  sensor_name %>% 
    toupper() %>%
    str_replace_all("_M_S", " [m/s]") %>%
    str_replace_all("([0-9]+)_([0-9])", ".") %>%
    str_replace_all("PERCENT", " [%]") %>% 
    str_replace_all("MBAR", " [mbar]") %>%
    str_replace_all("MEAN", "mean") %>% 
    str_replace_all("MIN", " Min") %>% 
    str_replace_all("SD", " SD") %>% 
    str_replace_all("HPA", " [hPa]") %>% 
    str_replace_all("]C", "C]")
}

create_ts_freq_dist_plot2 <- function(df,
                                      ib,
                                      max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_ts_freq_dist_plot2")
  df %>% 
    dplyr::select(c(ts_alpha_pl_capped, ts_z0_ll_capped,
                    all_of(max_height_sensor_name_optimal_table))) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    pivot_longer(c(ts_alpha_pl_capped,
                   ts_z0_ll_capped),
                 names_to = "names",
                 values_to = "values") %>% 
    mutate(names = names %>% 
             factor(labels = c(`ts_alpha_pl_capped` = "alpha",
                               `ts_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = values,
                      color = names),
                  bins = ib, 
                  show.legend = F,
                  size = 1.5) + 
    scale_color_manual(name = "Parameters", 
                       values = c("darkgreen"),
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = "alpha")+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(plot.title = element_text(size=24, hjust = 0.5, face = "bold"),
          axis.title = element_text(size = 20,
                                    face = "bold"),
          axis.text = element_text(size = 15, 
                                   face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(ia),
               colour = "darkgreen",
               linetype = 2, size = 1.25) +       
    geom_histogram(aes(x = values,
                       fill = max_ht_wind_speed_interval),
                   alpha = 0.5,
                   bins = ib) + 
    scale_fill_brewer(palette = "Dark2") +
    xlab(expression(bold("Value"))) +
    ylab("Count") +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = "Alpha",
         fill = "Wind Speed for Max \nSelected Height")+
    theme(plot.title = ggtext::element_markdown(size = 25,
                                                hjust = 0.5,face="bold"),
          axis.title = element_text(size = 16),
          axis.text = element_text(size = 12),
          legend.text = element_text(size = 8),
          legend.title = element_text(size= 10),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"))
  },error = function(e){
    print("create_ts_freq_dist_plot2 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

stylecolorlimit <- function(x, level = 3){
  print("stylecolorlimit")
  limit = (min(x, na.rm = T) -max(x, na.rm = T))/5
  c((min(x, na.rm = T) - 0.01), (max(x, na.rm = T) + 0.01))
}

create_value_box_ws <- function(df,
                                input.select_height){
  print("create_value_box_ws")
  c_s <- create_summary_const(df)
  c_s %>% 
    mutate(`Height[m]`= name %>% parse_number()) %>% 
    mutate(Law = ifelse(name %>% str_detect("pl"),"power","log")) %>% 
    mutate(`Windspeed[m/s]`=mean_ws %>% round(3)) %>%  
    dplyr::select(-c(name,mean_ws) )%>% 
    dplyr::select(2,1,3) %>% 
    arrange(desc(Law)) -> table
  table %>% 
    setnames(old = c("Law", "Height[m]", "Windspeed[m/s]"), 
             new = c("Law","Height [m]", "Windspeed [m/s]")) -> table_h
  
  table_h[order(table_h$`Height [m]`,table_h$Law),] -> sorted_table_h  
  return(sorted_table_h)
  
}

create_value_box_alpha_z0 <- function(df){
  print("create_value_box_alpha_z0")
  df %>%  
    select(constant_alpha_pl_capped,
           constant_z0_ll_capped) %>% 
    mutate_if(is.numeric,round,9) %>%  
    rename("Alpha" = constant_alpha_pl_capped, 
           "z0" = constant_z0_ll_capped) 
} 

create_value_box_alpha_z0_bymonth <- function(df){
  print("create_value_box_alpha_z0_bymonth")
  df %>%  
    select(bymonth_alpha_pl_capped,
           bymonth_z0_ll_capped) %>% 
    mutate_if(is.numeric,round,6) %>%  
    rename("Alpha" = bymonth_alpha_pl_capped, 
           "z0" = bymonth_z0_ll_capped) %>% 
    datatable(options = list(dom ="t",
                             pageLength = 20,
                             scrollX = TRUE,
                             lengthChange = FALSE,
                             columnDefs = list(list(className = 'dt-center', 
                                                    targets = "_all")))) %>% 
    formatStyle(fontSize = "10pt", "Alpha",
                `text-align` = 'center',
                fontWeight = 'bold',
                backgroundColor = "#FAEBEB") %>% 
    formatStyle(fontSize = "10pt", "z0",
                fontWeight = 'bold',
                `text-align` = 'center',
                backgroundColor =  "#F38F8F")
} 

create_value_box_alpha_z0_byhour <- function(df){
  print("create_value_box_alpha_z0_byhour")
  df %>%  
    select(byhour_alpha_pl_capped,
           byhour_z0_ll_capped) %>% 
    mutate_if(is.numeric,round,6) %>%  
    rename("Alpha" = byhour_alpha_pl_capped, 
           "Z0" = byhour_z0_ll_capped) %>% 
    datatable(options = list(dom = "t",
                             pageLength = 6,
                             columnDefs = list(list(className = 'dt-center', 
                                                    targets = 0:2)))) %>% 
    formatStyle(fontSize = "10pt", "Alpha",
                `text-align` = 'center',
                fontWeight = 'bold',
                backgroundColor = "#FAEBEB") %>% 
    formatStyle(fontSize = "10pt", "Z0",
                fontWeight = 'bold',
                `text-align` = 'center',
                backgroundColor =  "#F38F8F")
} 

create_bymonth_freq_dist_plot1 <- function(df,ib,ia,iz0){
  tryCatch({
  print("create_bymonth_freq_dist_plot1")
  df %>% 
    dplyr::select(c(time_window_id,
                    bymonth_alpha_pl_capped,
                    bymonth_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`bymonth_alpha_pl_capped` = "alpha", 
                               `bymonth_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", 
                       values = c("#009e7a"), 
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("Alpha"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(
      plot.title = element_text(size=20, hjust = 0.5),
      plot.subtitle = element_text(size = 15,
                                   hjust = 0.5),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      strip.text.x = element_text(size = 17, face = "bold")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(ia),
               colour = "#009e7a",
               linetype = 2, size = 1.25)  -> p1
  df %>% 
    dplyr::select(c(time_window_id,
                    bymonth_alpha_pl_capped,
                    bymonth_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`bymonth_alpha_pl_capped` = "alpha", 
                               `bymonth_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "Z[0]") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", 
                       values = c("#7471af"), 
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("z0"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(plot.title = element_text(size=20, hjust = 0.5),
          plot.subtitle = element_text(size = 15,
                                       hjust = 0.5),
          axis.title = element_text(size = 15, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text.x = element_text(size = 17, face = "bold")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(iz0),
               colour = "#7471af",
               linetype = 2, size = 1.25) -> p2
  
  p1 + p2
  },error = function(e){
    print("create_bymonth_freq_dist_plot1 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}

create_bymonth_freq_dist_plot2 <- function(df,ib,max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_bymonth_freq_dist_plot2")
  bymonth_master %>% 
    dplyr::select(c(bymonth_alpha_pl_capped, bymonth_z0_ll_capped,
                    all_of(max_height_sensor_name_optimal_table))) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    pivot_longer(c(bymonth_alpha_pl_capped,bymonth_z0_ll_capped),
                 names_to = "names",
                 values_to = "values") %>% 
    mutate(names = names %>% 
             factor(labels = c(`bymonth_alpha_pl_capped` = "alpha", 
                               `bymonth_z0_ll_capped` = "Z[0]"))) %>% 
    ggplot() + 
    geom_histogram(aes(x = values,
                       fill = max_ht_wind_speed_interval),
                   bins = ib) + 
    scale_fill_brewer(palette = "Dark2") +
    facet_wrap(~names, scales = "free", labeller = label_parsed) + 
    xlab(expression(bold("Value"))) +
    ylab(expression(bold("Count"))) +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = expression(bold("Frequency Distribution of Shear "~alpha~and~Z[0])),
         fill = "Wind Speed for Max \nSelected Height") +
    theme(plot.title = element_text(size = 25,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 17, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text = element_text(size = 18, face = "bold"),
          legend.text = element_text(face = "bold", size = 14),
          legend.title = element_text(face = "bold", size = 15)
    )
  },error = function(e){
    print("create_bymonth_freq_dist_plot2 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_byhour_freq_dist_plot1 <- function(df,ib,ia,iz0){
  tryCatch({
  print("create_byhour_freq_dist_plot1")
  df %>% 
    dplyr::select(c(time_window_id,byhour_alpha_pl_capped,byhour_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`byhour_alpha_pl_capped` = "alpha", `byhour_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", 
                       values = c("#009e7a"), 
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("Alpha"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(
      plot.title = element_text(size = 20, hjust = 0.5),
      plot.subtitle = element_text(size = 15,
                                   hjust = 0.5),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      strip.text.x = element_text(size = 17, face = "bold")
    ) +
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(
      xintercept = c(ia),
      colour = "#009e7a",
      linetype = 2,
      size = 1.25
    )  -> p1
  
  
  df %>% 
    dplyr::select(c(time_window_id,
                    byhour_alpha_pl_capped,
                    byhour_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`byhour_alpha_pl_capped` = "alpha", `byhour_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "Z[0]") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", 
                       values = c("#7471af"), 
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("z0")) +
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2)) +
    theme(
      plot.title = element_text(size = 20, hjust = 0.5),
      plot.subtitle = element_text(size = 15,
                                   hjust = 0.5),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      strip.text.x = element_text(size = 17, face = "bold")
    ) +
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(
      xintercept = c(iz0),
      colour = "#7471af",
      linetype = 2,
      size = 1.25
    ) -> p2
  
  p1 + p2
  },error = function(e){
    print("create_byhour_freq_dist_plot1 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })  
  
}

create_byhour_freq_dist_plot2 <- function(df,ib,max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_byhour_freq_dist_plot2")
  byhour_master %>% 
    dplyr::select(c(byhour_alpha_pl_capped, 
                    byhour_z0_ll_capped,
                    all_of(max_height_sensor_name_optimal_table))) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    pivot_longer(c(byhour_alpha_pl_capped,byhour_z0_ll_capped),
                 names_to = "names",
                 values_to = "values") %>% 
    mutate(names = names %>% 
             factor(labels = c(`byhour_alpha_pl_capped` = "alpha", 
                               `byhour_z0_ll_capped` = "Z[0]"))) %>% 
    ggplot() + 
    geom_histogram(aes(x = values,
                       fill = max_ht_wind_speed_interval),
                   bins = ib) + 
    scale_fill_brewer(palette = "Dark2") +
    facet_wrap(~names, scales = "free", labeller = label_parsed) + 
    xlab(expression(bold("Value"))) +
    ylab("Count") +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = expression(bold("Frequency Distribution of Shear "~alpha~and~Z[0])),
         fill = "Wind Speed for Max \nSelected Height") +
    theme(plot.title = element_text(size = 25,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 17, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text = element_text(size = 18, face = "bold"),
          legend.text = element_text(face = "bold", size = 14),
          legend.title = element_text(face = "bold", size = 15)
    ) 
  },error = function(e){
    print("create_byhour_freq_dist_plot2 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_by_month_hour_freq_dist_plot1 <- function(df,ib,ia,iz0){
  tryCatch({
  print("create_by_month_hour_freq_dist_plot1")
  df %>% 
    dplyr::select(c(time_window_id,by_month_hour_alpha_pl_capped,
                    by_month_hour_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`by_month_hour_alpha_pl_capped` = "alpha", 
                               `by_month_hour_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", 
                       values = c("#009e7a"), 
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("Alpha"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(plot.title = element_text(size=20, hjust = 0.5),
          plot.subtitle = element_text(size = 15,
                                       hjust = 0.5),
          axis.title = element_text(size = 15, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text.x = element_text(size = 17, face = "bold")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(ia),
               colour = "#009e7a",
               linetype = 2, size = 1.25)  -> p1
  
  df %>% 
    dplyr::select(c(time_window_id,by_month_hour_alpha_pl_capped,
                    by_month_hour_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`by_month_hour_alpha_pl_capped` = "alpha", 
                               `by_month_hour_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "Z[0]") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", values = c("#7471af"), labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("z0"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(
      plot.title = element_text(size = 20, hjust = 0.5),
      plot.subtitle = element_text(size = 15,
                                   hjust = 0.5),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      strip.text.x = element_text(size = 17, face = "bold")
    ) +
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(
      xintercept = c(iz0),
      colour = "#7471af",
      linetype = 2,
      size = 1.25
    ) -> p2
  
  p1 + p2
  },error = function(e){
    print("create_by_month_hour_freq_dist_plot1 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_by_month_hour_freq_dist_plot2 <- function(df,ib,max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_by_month_hour_freq_dist_plot2")
  df %>% 
    ungroup() %>%  
    select("by_month_hour_alpha_pl",
           "by_month_hour_z0_ll",
           all_of(max_height_sensor_name_optimal_table)) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    rename("alpha" = by_month_hour_alpha_pl) %>% 
    rename("z[0]" = by_month_hour_z0_ll) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    gather("names",
           "value",
           1:2) %>% 
    ggplot() + 
    geom_histogram(aes(x = value,
                       fill = max_ht_wind_speed_interval),
                   bins = ib) + 
    scale_fill_brewer(palette = "Dark2") +
    facet_wrap(~names, scales = "free", labeller = label_parsed) + 
    xlab(expression(bold("Value"))) +
    ylab(expression(bold("Count"))) +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = expression(bold("Frequency Distribution of Shear "~alpha~and~Z[0])),
         fill = "Wind Speed for Max \nSelected Height") +
    theme(plot.title = element_text(size = 25,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 17, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text = element_text(size = 18, face = "bold"),
          legend.text = element_text(face = "bold", size = 14),
          legend.title = element_text(face = "bold", size = 15)
    )
  },error = function(e){
    print("create_by_month_hour_freq_dist_plot2 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_dt_timestamp <- function(df,input.select_height){
  print("create_dt_timestamp")
  ts_s <- create_summary_ts(df)
  ts <- expand_grid(c("power","log"),
                    input.select_height,
                    c(0))
  colnames(ts) <- c("Law","Height[m]","Windspeed[m/s]")
  ts[,3] <- c(ts_s[,1],ts_s[,2])
  datatable(ts,
            filter = 'top',
            caption = "TIMESTAMP SUMMARY") %>% 
    formatStyle(fontSize = "10pt", "Law",
                backgroundColor = styleEqual(c("power","log"), 
                                             c("#FAEBEB", "#F38F8F"))) %>% 
    formatStyle(fontSize = "10pt", "Height[m]",
                `text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Windspeed[m/s]",
                `text-align` = 'left',
                color = styleInterval(c(3, 6, 9,12), 
                                      c('white', 'yellow', 'red','green','black')),
                background = styleColorBar( stylecolorlimit(ts$`Windspeed[m/s]`), 
                                            'lightblue',
                                            angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center') 
}

create_dt_constant <- function(df,input.select_height){
  print("create_dt_constant")
  c_s <- create_summary_const(df)
  c <- expand_grid(c("power","log"),
                   input.select_height,
                   c(0))
  colnames(c) <- c("Law","Height[m]","Windspeed[m/s]")
  c[,3] <- c(c_s[,1],c_s[,2])
  datatable(c,
            filter = 'top',
            caption = "CONSTANT SUMMARY") %>% 
    formatStyle(fontSize = "10pt", "Law",backgroundColor = styleEqual(c("power","log"),
                                                                      c("#FAEBEB", "#F38F8F"))) %>% 
    formatStyle(fontSize = "10pt", "Height[m]",
                `text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Windspeed[m/s]",
                `text-align` = 'left',
                color = styleInterval(c(3, 6, 9,12), 
                                      c('white', 'yellow', 'red','green','black')),
                background = styleColorBar( stylecolorlimit(c$`Windspeed[m/s]`), 
                                            'lightblue',
                                            angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center') 
}

create_dt_month <- function(df,input.select_height){
  print("create_dt_month")
  m_s <- create_summary_month(df)
  m <- expand_grid(c("power","log"),
                   input.select_height,
                   c(0))
  colnames(m) <- c("Law","Height[m]","Windspeed[m/s]")
  m[,3] <- c(m_s[,1],m_s[,2])
  datatable(m,
            filter = 'top',
            caption = "BY MONTH SUMMARY") %>% 
    formatStyle(fontSize = "10pt", "Law",
                backgroundColor = styleEqual(c("power","log"), 
                                             c("#FAEBEB", "#F38F8F"))) %>% 
    formatStyle(fontSize = "10pt", "Height[m]",
                `text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Windspeed[m/s]",
                `text-align` = 'left',
                color = styleInterval(c(3, 6, 9,12), 
                                      c('white', 'yellow', 'red','green','black')),
                background = styleColorBar( stylecolorlimit(m$`Windspeed[m/s]`), 
                                            'lightblue',
                                            angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center') 
}

create_dt_hour <- function(df,input.select_height){
  print("create_dt_hour")
  h_s <- create_summary_hour(df)
  h <- expand_grid(c("power","log"),
                   input.select_height,c(0))
  colnames(h) <- c("Law","Height[m]","Windspeed[m/s]")
  h[,3] <- c(h_s[,1],h_s[,2])
  datatable(h,filter = 'top',
            caption = "HOUR SUMMARY") %>% 
    formatStyle(fontSize = "10pt", "Law",
                backgroundColor = styleEqual(c("power","log"), 
                                             c("#FAEBEB", "#F38F8F"))) %>% 
    formatStyle(fontSize = "10pt", "Height[m]",
                `text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Windspeed[m/s]",
                `text-align` = 'left',
                color = styleInterval(c(3, 6, 9,12), 
                                      c('white', 'yellow', 'red','green','black')),
                background = styleColorBar(stylecolorlimit(h$`Windspeed[m/s]`), 'lightblue', angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center') 
}

create_dt_month_hour <- function(df,input.select_height){
  print("create_dt_month_hour")
  mh_s <- create_summary_month_hour(df)
  mh <- expand_grid(c("power","log"),
                    input.select_height,c(0))
  colnames(mh) <- c("Law","Height[m]","Windspeed[m/s]")
  mh[,3] <- c(mh_s[,1],mh_s[,2])
  mh[,3] %>% round(3) -> mh[,3]
  datatable(mh,filter = 'top',caption = "MONTH HOUR SUMMARY") %>% 
    formatStyle(fontSize = "10pt", "Law",backgroundColor = styleEqual(c("power","log"),
                                                                      c("#FAEBEB", "#F38F8F"))) %>% 
    formatStyle(fontSize = "10pt", "Height[m]",`text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Windspeed[m/s]",
                `text-align` = 'left',
                color = styleInterval(c(3, 6, 9,12), 
                                      c('white', 'yellow', 'red','green','black')),
                background = styleColorBar(stylecolorlimit(mh$`Windspeed[m/s]`), 'lightblue',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center')
}

create_dt_master <- function(df){ 
  print("create_dt_master")
  colnames(df) <- c("Law","Method","Height[m]","Windspeed[m/s]")
  df["Windspeed[m/s]"] <- round(df["Windspeed[m/s]"],3)
  datatable(df,
            filter = 'top',
            class = 'cell-border stripe',
            options = list(
              pageLength = 20, 
              columnDefs = list(list(className = 'dt-center', targets = "_all")),
              autoWidth = FALSE
            ))  %>%
    formatStyle(fontSize = "10pt", "Height[m]", 
                `text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Windspeed[m/s]",
                `text-align` = 'left',
                color = styleInterval(c(3, 6, 9,12), 
                                      c('white', 'green', 'red','black','golden')),
                background = styleColorBar(stylecolorlimit(df$`Windspeed[m/s]`), 
                                           'lightblue',
                                           angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", 'Law',
                backgroundColor = styleEqual(c("power","log"), c("#FAEBEB", "#F38F8F"))) %>% 
    formatStyle(fontSize = "10pt", 'Method' ,
                backgroundColor = styleEqual(c("timestamp","constant","month","hour","month_hour"), 
                                             c("ivory","lightcyan", "maize","honeydew","pink")))
}

create_dt_table_alpha_z0_month_hour <- function(df){
  print("create_dt_table_alpha_z0_month_hour")
  df %>% select(
    c(
      month,
      hour,
      by_month_hour_alpha_pl,
      by_month_hour_alpha_pl_capped,
      by_month_hour_z0_ll,
      by_month_hour_z0_ll_capped
    )
  ) %>%
    rename(
      "alpha" = by_month_hour_alpha_pl,
      "alpha_capped" = by_month_hour_alpha_pl_capped,
      "Z0" = by_month_hour_z0_ll,
      "Z0_capped" = by_month_hour_z0_ll_capped,
      "Month" = month,
      "Hour" = hour
    ) %>% 
    mutate(Hour = Hour %>% factor()) %>% 
    mutate_if(is.numeric, round, 3) %>%
    datatable(
      filter = 'top',
      class = 'cell-border stripe',
      options = list(pageLength = 20, 
                     autoWidth = TRUE)
    ) %>% 
    formatStyle(fontSize = "10pt", "alpha",
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,2), 'lightblue',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", "alpha_capped",
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar(c(0,2), 'yellow',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", "Z0",
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,6), 'orange',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", "Z0_capped",
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,6), 'pink',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", "Month",
                fontWeight = 'bold',
                `text-align` = 'center') %>% 
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                `text-align` = 'center')
}

create_ridge_plot_bymonth <- function(df,ib) {
  tryCatch({
  print("create_ridge_plot_bymonth")
  df %>%
    select(c(date_time,
             ts_alpha_pl_capped,
             ts_z0_ll_capped)) %>%
    mutate(Month = date_time %>%
             lubridate::month(label = TRUE)) %>%
    dplyr::select(-c(date_time)) %>%
    rename("alpha" = "ts_alpha_pl_capped", "z0" = "ts_z0_ll_capped") %>%
    gather("method", "value", 1:2)  %>%
    mutate(Month = Month %>% fct_rev()) %>%
    ggplot(aes(x = value, y = Month)) +
    geom_density_ridges2(
      aes(
        x = value,
        y = Month,
        fill = Month,
        alpha = 0.1
      ),
      show.legend =  FALSE,
      stat = "binline",
      bins = ib,
      scale = 2.2
    ) +
    facet_wrap( ~ method, scales = 'free') +
    ggtitle("Distribution of alpha and z0") +
    theme(
      plot.title = element_text(
        size = 25,
        hjust = 0.5,
        face = "bold"
      ),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      strip.text.x = element_text(size = 17, face = "bold")
    ) +
    xlim(c(-1,1.4))
  },error = function(e){
    print("create_ridge_plot_bymonth failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_ridge_plot_bymonth_max_ht <- function(df, ib,max_height_sensor_name_optimal_table) {
  tryCatch({
  print("create_ridge_plot_bymonth_max_ht")
  df %>%
    dplyr::select(c(
      date_time,
      ts_alpha_pl_capped,
      ts_z0_ll_capped,
      all_of(max_height_sensor_name_optimal_table)
    )) %>%
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>%
    mutate(Month = date_time %>%
             lubridate::month(label = TRUE)) %>%
    dplyr::select(-c(date_time)) %>%
    rename("alpha" = "ts_alpha_pl_capped",
           "z0" = "ts_z0_ll_capped") %>%
    gather("method", "value", 1:2) %>%
    arrange(max_ht_ws)  %>%
    mutate(
      max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(),
      method = method %>% factor(),
      Month = Month %>% factor()
    ) %>%
    ggplot(aes(x = value, y = Month)) +
    geom_density_ridges2(
      aes(
        x = value,
        y = Month,
        fill = max_ht_wind_speed_interval),
      alpha = 0.9,
      stat = "binline",
      bins = ib,
      scale = 2.2
    ) +
    facet_wrap( ~ method, scales = 'free') +
    ggtitle("Distribution of alpha and z0") +
    theme(
      plot.title = element_text(
        size = 25,
        hjust = 0.5,
        face = "bold"
      ),
      legend.title = element_blank(),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      strip.text.x = element_text(size = 17, face = "bold")
    )
  },error = function(e){
    print("create_ridge_plot_bymonth_max_ht failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_ridge_plot_selected_bymonth <-
  function(df,ib, input.bymonth_select) {
    tryCatch({
    print("create_ridge_plot_selected_bymonth")
    df %>%
      select(c(date_time, 
               ts_alpha_pl_capped,
               ts_z0_ll_capped)) %>%
      mutate(Month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      dplyr::select(-c(date_time)) %>%
      rename("alpha" = "ts_alpha_pl_capped",
             "z0" = "ts_z0_ll_capped") %>%
      filter(Month %in% input.bymonth_select) %>%
      gather("method", "value", 1:2) %>%
      mutate(Month = Month %>% fct_rev()) %>%
      ggplot() +
      geom_density_ridges2(
        aes(
          x = value,
          y = Month,
          fill = Month),
        alpha = 0.1,
        show.legend = FALSE,
        stat = "binline",
        bins = ib,
        scale = 1.2
      ) +
      facet_wrap( ~ method, scales = 'free') +
      ggtitle("Distribution of alpha and z0") +
      theme(
        plot.title = element_text(
          size = 25,
          hjust = 0.5,
          face = "bold"
        ),
        axis.title = element_text(size = 15, face = "bold"),
        axis.text = element_text(size = 13, face = "bold"),
        panel.background = element_rect(fill = "white",colour = "white"),
        plot.background = element_rect(fill = "white",colour = "white"),
        strip.text.x = element_text(size = 17, face = "bold")
      )
    },error = function(e){
      print("create_ridge_plot_selected_bymonth failed")
      cat("ERROR :",conditionMessage(e), "\n")
      
      no_data_plot()
    })
  }

create_ridge_plot_selected_bymonth_max_ht <-
  function(df, 
           ib,
           input.bymonth_select,
           max_height_sensor_name_optimal_table) {
    tryCatch({
    print("create_ridge_plot_selected_bymonth_max_ht")
    df %>%
      dplyr::select(c(
        date_time,
        ts_alpha_pl_capped,
        ts_z0_ll_capped,
        all_of(max_height_sensor_name_optimal_table)
      )) %>%
      rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
      mutate(
        max_ht_wind_speed_interval = case_when(
          max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
          max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
          max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
          max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
          TRUE                      ~ "> 12 m/s"
        )
      ) %>%
      mutate(Month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      dplyr::select(-c(date_time)) %>%
      filter(Month %in% input.bymonth_select) %>%
      rename("alpha" = "ts_alpha_pl_capped", "z0" = "ts_z0_ll_capped") %>%
      gather("method", "value", 1:2) %>%
      arrange(max_ht_ws)  %>%
      mutate(
        max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(),
        method = method %>% factor(),
        Month = Month %>% factor()
      ) %>%
      ggplot(aes(x = value, y = Month)) +
      geom_density_ridges2(
        aes(
          x = value,
          y = Month,
          fill = max_ht_wind_speed_interval),
        alpha = 0.9,
        stat = "binline",
        bins = ib,
        scale = 1
      ) +
      facet_wrap( ~ method, scales = 'free') +
      ggtitle("Distribution of alpha and z0") +
      theme(
        plot.title = element_text(
          size = 25,
          hjust = 0.5,
          face = "bold"
        ),
        axis.title = element_text(size = 15, face = "bold"), 
        panel.background = element_rect(fill = "white",colour = "white"),
        plot.background = element_rect(fill = "white",colour = "white"),
        axis.text = element_text(size = 13, face = "bold"),
        legend.title = element_blank(),
        strip.text.x = element_text(size = 17, face = "bold")
      )
    },error = function(e){
      print("create_ridge_plot_selected_bymonth_max_ht failed")
      cat("ERROR :",conditionMessage(e), "\n")
      
      no_data_plot()
    })
  }

create_ridge_plot_selected_byhour <-
  function(df, ib, input.byhour_select) {
    tryCatch({
    print("create_ridge_plot_selected_byhour")
    df %>%
      select(c(date_time,
               ts_alpha_pl_capped,
               ts_z0_ll_capped)) %>%
      mutate(hour = date_time %>% hour()) %>%
      dplyr::select(-c(date_time)) %>%
      rename("alpha" = "ts_alpha_pl_capped",
             "z0" = "ts_z0_ll_capped") %>%
      filter(hour %in% input.byhour_select) %>%
      gather("method", "value", 1:2)  %>%
      mutate(hour = hour %>% factor()) %>%
      ggplot() +
      geom_density_ridges2(
        aes(
          x = value,
          y = hour,
          fill = hour),
        alpha = 0.1,
        show.legend = FALSE,
        stat = "binline",
        bins = ib,
        scale = 2.2
      ) +
      facet_wrap( ~ method,
                  scales = "free") +
      ggtitle("Distribution of alpha and z0") +
      theme(
        plot.title = element_text(
          size = 25,
          hjust = 0.5,
          face = "bold"
        ),
        axis.title = element_text(size = 15, face = "bold"),
        panel.background = element_rect(fill = "white",colour = "white"),
        plot.background = element_rect(fill = "white",colour = "white"),
        axis.text = element_text(size = 13, face = "bold"),
        strip.text.x = element_text(size = 17, face = "bold")
      )
    },error = function(e){
      print("create_ridge_plot_selected_byhour failed")
      cat("ERROR :",conditionMessage(e), "\n")
      
      no_data_plot()
    })
  }

create_ridge_plot_selected_byhour_max_ht <-
  function(df,ib,input.byhour_select,
           max_height_sensor_name_optimal_table) {
    tryCatch({
    print("create_ridge_plot_selected_byhour_max_ht")
    df %>%
      dplyr::select(c(
        date_time,
        ts_alpha_pl_capped,
        ts_z0_ll_capped,
        all_of(max_height_sensor_name_optimal_table)
      )) %>%
      rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
      mutate(
        max_ht_wind_speed_interval = case_when(
          max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
          max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
          max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
          max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
          TRUE                      ~ "> 12 m/s"
        )
      ) %>%
      mutate(hour = date_time %>% hour()) %>%
      dplyr::select(-c(date_time)) %>%
      rename("alpha" = "ts_alpha_pl_capped", "z0" = "ts_z0_ll_capped") %>%
      filter(hour %in% input.byhour_select) %>%
      gather("method", "value", 1:2) %>%
      arrange(max_ht_ws) %>%
      mutate(
        max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(),
        method = method %>% factor(),
        hour = hour %>% factor()
      ) %>%
      ggplot(aes(x = value, y = hour)) +
      geom_density_ridges2(
        aes(
          x = value,
          y = hour,
          fill = max_ht_wind_speed_interval),
        alpha = 0.9,
        stat = "binline",
        bins = ib,
        scale = 2.2
      ) +
      facet_wrap( ~ method, scales = "free") +
      ggtitle("Distribution of alpha and z0") +
      theme(
        plot.title = element_text(
          size = 25,
          hjust = 0.5,
          face = "bold"
        ),
        axis.title = element_text(size = 15, face = "bold"),
        legend.title = element_blank(),
        panel.background = element_rect(fill = "white",colour = "white"),
        plot.background = element_rect(fill = "white",colour = "white"),
        axis.text = element_text(size = 13, face = "bold"),
        strip.text.x = element_text(size = 17, face = "bold")
      )
    },error = function(e){
      print("create_ridge_plot_selected_byhour_max_ht failed")
      cat("ERROR :",conditionMessage(e), "\n")
      
      no_data_plot()
    })
  }

create_ts_freq_dist_plot1 <- function(df,ib,ia,iz0){
  tryCatch({
  print("create_ts_freq_dist_plot1")
  df %>% 
    dplyr::select(c(time_window_id,
                    ts_alpha_pl_capped,
                    ts_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`ts_alpha_pl_capped` = "alpha", 
                               `ts_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters", 
                       values = c("#009e7a"), 
                       labels = c(expression(alpha), expression(Z[0]))) + 
    labs(title = paste0("Alpha"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(legend.position = "top",
          plot.title = element_text(size=20, hjust = 0.5),
          plot.subtitle = element_text(size = 15,
                                       hjust = 0.5),
          axis.title = element_text(size = 15, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text.x = element_text(size = 17, face = "bold")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(ia),
               colour = "#009e7a",
               linetype = 2, size = 1.25)  -> p1
  
  
  df %>% 
    dplyr::select(c(time_window_id,
                    ts_alpha_pl_capped,
                    ts_z0_ll_capped)) %>% 
    pivot_longer(-time_window_id,
                 names_to = "names",
                 values_to = "value") %>%
    mutate(names = names %>% 
             factor(labels = c(`ts_alpha_pl_capped` = "alpha", 
                               `ts_z0_ll_capped` = "Z[0]"))) %>% 
    filter(names == "Z[0]") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, 
                  size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters",
                       values = c("#7471af"), 
                       labels = c(expression(alpha), 
                                  expression(Z[0]))) + 
    labs(title = paste0("z0"))+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(
      plot.title = element_text(size=20, hjust = 0.5),
      plot.subtitle = element_text(size = 15,
                                   hjust = 0.5),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      strip.text.x = element_text(size = 17, face = "bold")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(iz0),
               colour = "#7471af",
               linetype = 2, 
               size = 1.25) -> p2
  
  p1 + p2
  },error = function(e){
    print("create_ts_freq_dist_plot1 failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}  

create_optimal_heights <- function(input.select_height,input.windsensor,input.hts_for_computation){
  print("create_optimal_heights")
  tibble(input_heights = input.select_height,
         nearest_sensor_heights = input.select_height %>% 
           map_dbl(get_nearest_height_val,
                   input.windsensor %>% 
                     parse_number()),
         nearest_override_sensor_heights = input.select_height %>% 
           map_dbl(get_nearest_height_val,
                   input.hts_for_computation)) %>% 
    mutate(nearest_override_sensor_heights_colname = 
             paste0("ws_",
                    nearest_override_sensor_heights,
                    "_mean_m_s")) 
}

f <- function(k) {
  print("f")
  step <- k
  function(x) seq(floor(min(x)), ceiling(max(x)), by = step)       
}

create_constant_plot <- function(ws_constant,
                                 constant_predicted_transposed,
                                 constant_predicted_transposed_ml,
                                 heights,input.hts_for_computation,
                                 input.select_height,system_name,subtitle_name,value_box_alpha_z0){
  
 
  tryCatch({
    
    print("create_constant_plot")
    
    ws_constant<-ws_constant %>% mutate(sensors="Existing sensors")
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(10) -> set_limits
    
    
    constant_predicted_transposed_ml %>%
      pivot_wider(names_from = "law", values_from = "ws") %>%
      clean_names() -> df1
    df1 %>%
      pivot_longer(-1) %>%
      filter(height<= set_limits) %>%
      pull(value) -> v1
    
    v1[!is.infinite(v1)] %>%
      max(na.rm= TRUE) %>%
      ceiling() %>%
      sum(0.5)-> set_x_limits
    
    df1[df1 == -Inf] <- 0
    if(sum(is.na(df1$power_law))>=2){
    df1$power_law <- rollmean(df1$power_law,3,fill="extend")
    }else{
      df1$power_law <- df1$power_law
    }
    
    val <- value_box_alpha_z0$z0
    
    if(val < 0.001){
      val <- formatC(val, format = "e", digits = 2)
    }else{
      val <- formatC(val, format = "f", digits = 6)
    }
    
    paste0("Alpha: ",round(value_box_alpha_z0$Alpha, 4),", Z0: ",val) -> plot_sub
    
    #ploting starts from here
    ggplot(df1, aes(x = power_law,
                    height )) +
      geom_line(data = df1,
                aes(x = power_law,
                    y = height),
                color = "red",
                linetype = 2,
                alpha = 0.6) +
      geom_line(data = df1,
                aes(x = log_law,
                    y = height),
                color = "green",
                linetype = 2,
                alpha = 0.6) +
      geom_point(data = ws_constant,
                 aes(x = ws,
                     y = ht,
                     shape = sensors ),
                 colour = "#7570B3",
                 size = 5,
                 stroke = 1,     
                 show.legend = T
      ) +
      geom_point(data = constant_predicted_transposed,
                 aes(x = ws,
                     y = height,
                     color = law,
                     shape = law),
                 show.legend = T,
                 size = 5) +
      
      labs(title = system_name,
           subtitle = plot_sub,
           x = "Mean Wind Speed (m/s)",
           y = "Height Above Ground (m)", color = "") +
      
      guides(shape = guide_legend(title.theme = element_blank(), title.position = 'right' ,title.hjust = 0.5, order = 2, override.aes = 
                                    list(shape=c(4,2,0) ,color = c("#7570B3","#1B9E77","#D95F02"))))+
      
      guides(fill = FALSE, colour = "none")+
      scale_color_manual( values = c("#1B9E77","#D95F02"))+
      scale_shape_manual(values = c("Existing sensors" = 4, 
                                    "Log Law" = 2, 
                                    "Power Law" = 0))+
      theme_bw(base_size = 8) +
      scale_y_continuous(expand = c(0,0),breaks = seq(0,set_limits,
                                                      by = 10),
                         limits = c(0,set_limits)) +
      # scale_x_continuous(breaks = seq(0:25),
      #                    limits = c(3,set_x_limits)) +
      scale_x_continuous(expand = c(0,0),breaks = seq(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling),
                                                      by = 1),
                         limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
      theme(panel.grid.major = element_line("gray",
                                            linetype = 1),
            plot.title = element_text(size = 17, face = "bold"),
            plot.subtitle = element_text(size = 13, face = "bold", colour = "#414141"),
            axis.title = element_text(size = 17, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            legend.text = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 16),
            panel.background = element_rect(fill = "white",colour = "white"),
            plot.background = element_rect(fill = "white",colour = "white"),
            legend.position = "right" , legend.key.size = unit(1.0, "cm"))
  },error = function(e){
    print("create_constant_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
  
}


create_bydirection_plot <- function(ws_bydirection_filtered,
                                    bydirection_predicted_transposed_filtered,
                                    bydirection_predicted_transposed_filtered_ml,
                                    heights,input.hts_for_computation,
                                    input.select_height,system_name,subtitle_name){
  tryCatch({
    print("create_bydirection_plot")
    # ws_bydirection_filtered<-ws_bydirection_filtered %>% mutate(sensors="Existing sensors")
    ws_bydirection_filtered <- ws_bydirection_filtered %>%
      mutate(sensors = "Existing sensors",direction = as.factor(direction))
    
    col_direction<-ws_bydirection_filtered %>% pu(direction) %>% length()
    
    
    if(col_direction<=12){
      col_n<-col_direction
    }else{
      col_n<-12
    }
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(20) -> set_limits
    
    bydirection_predicted_transposed_filtered_ml %>% 
      pivot_wider(names_from = "law", values_from = "ws") %>% 
      clean_names() %>% 
      rename(power_law = predicted_wind_speeds_pl,
             log_law = predicted_wind_speeds_ll) -> df1
    
    df1 %>% 
      select(-c(direction_id, direction)) %>% 
      pivot_longer(-1) %>% 
      filter(height<= set_limits ) %>% 
      pull(value) -> v1
    
    v1[!is.infinite(v1)] %>% 
      max(na.rm= TRUE) %>% 
      ceiling() %>% 
      sum(2)-> set_x_limits
    if(set_x_limits > 25){
      set_x_limits <- 25
    }
    n <- df1 %>% pull(direction) %>% n_distinct()
    # df1 %>% 
    #   mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
    #                                                      "SE","SSE","S","SSW","SW","WSW",
    #                                                      "W","WNW","NW","NNW"))) %>% arrange(direction) -> df1
    df1 %>% 
      pivot_longer(-c(1:3))  -> df1_filtered 
    # filter(value>=3) -> df1_filtered
    
    
    df1_filtered$direction<-as.factor(df1_filtered$direction)
    df1_filtered$name<-as.factor(df1_filtered$name)
    bydirection_predicted_transposed_filtered$law<-as.factor(bydirection_predicted_transposed_filtered$law)
    bydirection_predicted_transposed_filtered$direction<-as.factor(
      bydirection_predicted_transposed_filtered$direction)
    df1$direction<-as.factor(df1$direction)
    ws_bydirection_filtered$sensors<-as.factor(ws_bydirection_filtered$sensors)
    
    df1_filtered %>%
      mutate(name = ifelse(name == "log_law","Log law","Power law")) -> df1_filtered
    
    # bydirection_predicted_transposed_filtered %>% 
    #   filter(law == "Power Law") %>%  select(-direction) -> bydirection_predicted_transposed_filtered_power
    # 
    # bydirection_predicted_transposed_filtered %>% 
    #   filter(law == "Log Law") %>% select(-direction) -> bydirection_predicted_transposed_filtered_log
    
    # Ensure 'direction' is a factor (if not already)
    bydirection_predicted_transposed_filtered$direction <- as.factor(bydirection_predicted_transposed_filtered$direction)
    
    # Filter Power Law rows
    bydirection_predicted_transposed_filtered %>%
      filter(law == "Power Law") -> bydirection_predicted_transposed_filtered_power
    
    # Filter Log Law rows
    bydirection_predicted_transposed_filtered %>%
      filter(law == "Log Law") -> bydirection_predicted_transposed_filtered_log
    
    df1_filtered %>% 
      mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                         "SE","SSE","S","SSW","SW","WSW",
                                                         "W","WNW","NW","NNW"))) %>% arrange(direction) -> df1_filtered
    bydirection_predicted_transposed_filtered %>% 
      mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                         "SE","SSE","S","SSW","SW","WSW",
                                                         "W","WNW","NW","NNW"))) %>% arrange(direction) -> bydirection_predicted_transposed_filtered
    df1_filtered %>%
      filter_all(all_vars(!is.infinite(.))) -> df1_filtered
    
    present_dirs <- unique(c(
      as.character(df1_filtered$direction),
      as.character(ws_bydirection_filtered$direction),
      as.character(bydirection_predicted_transposed_filtered$direction)
    ))
    present_dirs <- present_dirs[!is.na(present_dirs)]
    
    if (nrow(df1) == 0) {
      ggplot() +
        labs(title = "No Data")
    }  else {
      ggplot()+
        geom_line(data= df1_filtered,aes(x= value, y=height, color= direction,linetype = name),show.legend = T,
                  alpha =0.9)+
        
        geom_point(data = ws_bydirection_filtered,
                   aes(x = ws,
                       y = ht,shape=sensors,
                       color = direction),
                   size = 5, 
                   stroke = 1,
                   show.legend = T) +
        geom_point(data = bydirection_predicted_transposed_filtered_power,
                   aes(x = ws,
                       y = height,
                       shape = law,
                       color= direction),
                   show.legend = T,
                   size = 5) +
        geom_point(data = bydirection_predicted_transposed_filtered_log,
                   aes(x = ws,
                       y = height,
                       shape = law,
                       color = direction),
                   show.legend = F,
                   size = 5) +
        geom_point(data = bydirection_predicted_transposed_filtered,
                   aes(x = ws,
                       y = height,
                       color=direction),
                   show.legend = T, alpha = 0,
                   size = 5) +
        guides(linetype = guide_legend(override.aes = list(shape = c(NA,NA)))) +
        guides(color = guide_legend(override.aes = list(shape = c(NA)))) +
        guides(shape = guide_legend(override.aes = list(linetype = c(0),color = c("#808080","#808080","#808080"),shape=c(4,2,0),size = 3))) +
        labs(title = system_name,
             subtitle = subtitle_name,
             x = "Mean Wind Speed (m/s)",
             y = "Height Above Ground (m)",shape="",color="Direction",linetype =NULL) +
        theme_bw(base_size = 8) +
        scale_y_continuous(expand = c(0, 0),breaks = seq(0,set_limits,
                                                         by = 10),
                           limits = c(0,set_limits)) +
        # scale_x_continuous(breaks = seq(0:25),
        #                    limits = c(3,set_x_limits)) +
        scale_x_continuous(expand = c(0,0), breaks = seq(3:25),
                           limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
        # guides(shape = guide_legend(title.theme = element_blank() , title.position = 'right' ,title.hjust = 0.5, order = 2, override.aes = 
        #                               list(shape=c(4,2,0),color = c("#7570B3","#1B9E77","#D95F02"))))+
        # guides(fill = FALSE)+
        # guides(color = guide_legend(order = 2,nrow=6,override.aes = list(alpha = 1))) +
        # # guides(col = guide_legend(nrow = 6))+
        scale_shape_manual(values = c("Existing sensors" = 4, 
                                      "Log Law" = 2, 
                                      "Power Law" = 0))+ 
        scale_color_manual(
          values = c(
            "N"   = "#E41A1C",  # Red
            "NNE" = "#377EB8",  # Blue
            "NE"  = "#4DAF4A",  # Green
            "ENE" = "#984EA3",  # Purple
            "E"   = "#FF7F00",  # Orange
            "ESE" = "#FFFF33",  # Yellow
            "SE"  = "#A65628",  # Brown
            "SSE" = "#F781BF",  # Pink
            "S"   = "#999999",  # Grey
            "SSW" = "#1B9E77",  # Teal
            "SW"  = "#D95F02",  # Dark Orange
            "WSW" = "#7570B3",  # Violet
            "W"   = "#E7298A",  # Magenta
            "WNW" = "#66A61E",  # Olive Green
            "NW"  = "#E6AB02",  # Mustard
            "NNW" = "#A6761D"   # Dark Brown
          ),
          breaks = present_dirs,
          drop = TRUE
        )+
        theme(panel.grid.major = element_line("gray",
                                              linetype = 1),
              panel.grid.minor = element_line("gray"),
              plot.title = element_blank(),
              plot.subtitle = element_blank(),
              axis.title = element_text(size = 15, face = "bold"),
              axis.text = element_text(size = 13, face = "bold"),
              legend.text = element_text(face = "bold", size = 8),
              legend.title = element_text(face = "bold", size = 12, hjust = 0.5),
              legend.key.size = unit(0.5, "cm"),
              legend.title.align=0.5,
              legend.position = "right",
              panel.background = element_rect(fill = "white",colour = "white"),
              plot.background = element_rect(fill = "white",colour = "white")
        )}
  },error = function(e){
    print("create_bydirection_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_bymonth_plot <- function(ws_bymonth_filtered,
                                bymonth_predicted_transposed_filtered,
                                bymonth_predicted_transposed_filtered_ml,
                                heights,input.hts_for_computation,
                                input.select_height,system_name,subtitle_name){
  
  
  tryCatch({
    print("create_bymonth_plot")
    #ws_bymonth_filtered<-ws_bymonth_filtered %>% mutate(sensors="Existing sensors")
    ws_bymonth_filtered<-ws_bymonth_filtered %>% mutate(sensors="Existing sensors",month = as.factor(month))
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(10) -> set_limits
    
    col_n<-ws_bymonth_filtered %>% pull(month) %>% length()
    
    bymonth_predicted_transposed_filtered_ml %>% 
      pivot_wider(names_from = "law", values_from = "ws") %>% 
      clean_names() %>% 
      rename(power_law = predicted_wind_speeds_pl,
             log_law = predicted_wind_speeds_ll) -> df1
    df1 %>% 
      select(-c(time_window_id, month)) %>% 
      pivot_longer(-1) %>% 
      filter(height<= set_limits) %>% 
      pull(value) -> v1
    
    v1[!is.infinite(v1)] %>% 
      max(na.rm= TRUE) %>% 
      ceiling() %>% 
      sum(0.5)-> set_x_limits
    
    df1 %>% 
      pivot_longer(-c(1:3))-> df1_filtered
    
    n <- df1 %>% pull(month) %>% n_distinct()
    
    df1_filtered$month<-as.factor(df1_filtered$month)
    df1_filtered$name<-as.factor(df1_filtered$name)
    bymonth_predicted_transposed_filtered$law<-as.factor(bymonth_predicted_transposed_filtered$law)
    bymonth_predicted_transposed_filtered$month<-as.factor(bymonth_predicted_transposed_filtered$month)
    df1$month<-as.factor(df1$month)
    ws_bymonth_filtered$sensors<-as.factor(ws_bymonth_filtered$sensors)
    
    df1_filtered %>%
      mutate(name = ifelse(name == "log_law","Log law","Power law")) -> df1_filtered
    
    # bymonth_predicted_transposed_filtered %>% 
    #   filter(law == "Power Law") %>%  select(-month) -> bymonth_predicted_transposed_filtered_power
    # 
    # bymonth_predicted_transposed_filtered %>% 
    #   filter(law == "Log Law") %>% select(-month) -> bymonth_predicted_transposed_filtered_log
    
    bymonth_predicted_transposed_filtered$month <- as.factor(bymonth_predicted_transposed_filtered$month)
    
    bymonth_predicted_transposed_filtered %>% 
      filter(law == "Power Law") -> bymonth_predicted_transposed_filtered_power
    
    bymonth_predicted_transposed_filtered %>% 
      filter(law == "Log Law") -> bymonth_predicted_transposed_filtered_log
    
    
    df1_filtered %>%
      filter_all(all_vars(!is.infinite(.))) -> df1_filtered
    
    if (nrow(df1) == 0) {
      ggplot() +
        labs(title = "No Data")
    }  else {
      ggplot()+
        geom_line(data= df1_filtered,aes(x= value, y=height,  color= month,linetype =name),show.legend = T,
                  alpha =0.9)+
        
        geom_point(data = ws_bymonth_filtered,
                   aes(x = ws,
                       y = ht,shape=sensors,
                       color = month),
                   size = 5,
                   stroke = 1,
                   show.legend = T) +
        geom_point(data = bymonth_predicted_transposed_filtered_power,
                   aes(x = ws,
                       y = height,
                       shape = law,
                       color= month),
                   show.legend = T,
                   size = 5)+
        geom_point(data = bymonth_predicted_transposed_filtered_log,
                   aes(x = ws,
                       y = height,
                       shape = law,
                       color = month),
                   show.legend = T,
                   size = 5) +
        geom_point(data = bymonth_predicted_transposed_filtered,
                   aes(x = ws,
                       y = height,
                       shape = law,
                       color = month),
                   show.legend = F, alpha = 0,
                   size = 5) +
        guides(shape = guide_legend(override.aes = list(linetype = c(0),shape=c(4,2,0),color = c("#808080","#808080","#808080"),size = 3))) +
        guides(linetype = guide_legend(override.aes = list(shape = c(NA,NA)))) +
        guides(color = guide_legend(override.aes = list(shape = c(NA)))) +
        labs(title = system_name,
             subtitle = subtitle_name,
             x = "Mean Wind Speed (m/s)",
             y = "Height Above Ground (m)",shape="",color="Month",linetype =NULL) +
        theme_bw(base_size = 8) +
        scale_y_continuous(expand = c(0,0),breaks = seq(0,set_limits,
                                                        by = 10),
                           limits = c(0,set_limits)) +
        # scale_x_continuous(breaks = seq(0:25),
        #                    limits = c(3,set_x_limits)) +
        scale_x_continuous(expand = c(0,0), breaks = seq(3:25),
                           limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
        # guides(shape = guide_legend(title.position = 'right' ,title.hjust = 0.5, order = 2, override.aes = 
        #                               list(shape=c(4,2,0) 
        #                                    
        #                               )))+
        # guides(fill = FALSE)+
        # guides(col = guide_legend(nrow = 6))+
        # scale_color_manual(values = color_pallete(n))+
        scale_shape_manual(values = c("Existing sensors" = 4, 
                                      "Log Law" = 2, 
                                      "Power Law" = 0))+ 
        theme(panel.grid.major = element_line("gray",
                                              linetype = 1),
              panel.grid.minor = element_line("gray"),
              plot.title = element_blank(),
              plot.subtitle = element_blank(),
              axis.title = element_text(size = 15, face = "bold"), 
              axis.text = element_text(size = 13, face = "bold"),
              legend.text = element_text(face = "bold", size = 14),
              legend.title = element_text(face = "bold", size = 16, hjust = 0.5),
              legend.key.size = unit(0.5, "cm"), 
              legend.title.align=0.5,
              panel.background = element_rect(fill = "white",colour = "white"),
              plot.background = element_rect(fill = "white",colour = "white")
        )
      
    }
  },error = function(e){
    print("create_bymonth_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}

create_byhour_plot <- function(ws_byhour_filtered,
                               byhour_predicted_transposed_filtered,
                               byhour_predicted_transposed_ml_filtered,
                               heights,input.hts_for_computation,
                               input.select_height,system_name,subtitle_name){
  tryCatch({
    print("create_byhour_plot")
    # ws_byhour_filtered<-ws_byhour_filtered %>% mutate(sensors="Existing sensors")
    ws_byhour_filtered <- ws_byhour_filtered %>%
      mutate(sensors = "Existing sensors",hour = as.factor(hour))  # Ensure hour exists and is a factor
    
    
    col_hour<-ws_byhour_filtered %>% pu(hour) %>% length()
    
    if(col_hour<=4){
      col_n<-col_hour
      
    }else{
      col_n<-4
    }
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(10) -> set_limits
    
    byhour_predicted_transposed_ml_filtered %>%
      pivot_wider(names_from = "law", values_from = "ws") %>% 
      clean_names() -> df1
    
    df1 %>% 
      select(-c(time_window_id, hour)) %>% 
      pivot_longer(-1) %>% 
      filter(height<= set_limits) %>% 
      pull(value) -> v1
    
    v1[!is.infinite(v1)] %>% 
      max(na.rm= TRUE) %>% 
      ceiling() %>% 
      sum(0.5)-> set_x_limits
    
    df1 %>% 
      pivot_longer(-c(1:3))-> df1_filtered
    
    n <- df1 %>% pull(hour) %>% n_distinct()
    
    df1_filtered$hour<-as.factor(df1_filtered$hour)
    df1_filtered$name<-as.factor(df1_filtered$name)
    byhour_predicted_transposed_filtered$law<-as.factor(byhour_predicted_transposed_filtered$law)
    byhour_predicted_transposed_filtered$hour<-as.factor(byhour_predicted_transposed_filtered$hour)
    df1$hour<-as.factor(df1$hour)
    ws_byhour_filtered$sensors<-as.factor(ws_byhour_filtered$sensors)
    
    df1_filtered %>%
      mutate(name = ifelse(name == "log_law","Log law","Power law")) -> df1_filtered
    
    # Ensure 'hour' is a factor for coloring/grouping
    byhour_predicted_transposed_filtered$hour <- as.factor(byhour_predicted_transposed_filtered$hour)
    
    # Filter by law type without dropping the 'hour' column
    byhour_predicted_transposed_filtered %>%
      filter(law == "Power Law") -> byhour_predicted_transposed_filtered_power
    
    byhour_predicted_transposed_filtered %>%
      filter(law == "Log Law") -> byhour_predicted_transposed_filtered_log
    
    
    # byhour_predicted_transposed_filtered %>% 
    #   filter(law == "Power Law") %>%  select(-hour) -> byhour_predicted_transposed_filtered_power
    # 
    # byhour_predicted_transposed_filtered %>% 
    #   filter(law == "Log Law") %>% select(-hour) -> byhour_predicted_transposed_filtered_log
    # 
    df1_filtered %>%
      filter_all(all_vars(!is.infinite(.))) -> df1_filtered
    ggplot()+
      geom_line(data= df1_filtered,aes(x= value, y=height, color= hour,linetype =name),show.legend = T,
                alpha =0.9)+
      
      geom_point(data = ws_byhour_filtered,
                 aes(x = ws,
                     y = ht,
                     shape = sensors,
                     color = hour),  # dynamic color mapping
                 size = 5, 
                 stroke = 1,
                 show.legend = T)+
      geom_point(data = byhour_predicted_transposed_filtered_power,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color= hour),
                 show.legend = T,
                 size = 5)+
      geom_point(data = byhour_predicted_transposed_filtered_log,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color = hour),
                 show.legend = T,
                 size = 5) +
      geom_point(data = byhour_predicted_transposed_filtered,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color = hour),
                 show.legend = F, alpha = 0,
                 size = 5) +
      guides(shape = guide_legend(override.aes = list(linetype = c(0),shape=c(4,2,0),color = c("#808080","#808080","#808080"),size = 3))) +
      guides(linetype = guide_legend(override.aes = list(shape = c(NA,NA)))) +
      guides(color = guide_legend(override.aes = list(shape = c(NA)))) +
      labs(title = system_name,
           subtitle = subtitle_name,
           x = "Mean Wind Speed (m/s)",
           y = "Height Above Ground (m)",shape="",color="Hour",linetype =NULL) +
      theme_bw(base_size = 8) +
      # theme(legend.title.align=0.5)+
      scale_y_continuous(expand=c(0,0),breaks = seq(0,set_limits,
                                                    by = 10),
                         limits = c(0,set_limits)) +
      # scale_x_continuous(breaks = seq(0:25),
      #                    limits = c(3,set_x_limits)) +
      scale_x_continuous(expand = c(0,0), breaks = seq(3:25),
                         limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
      # guides(shape = guide_legend(title.position = 'right' ,title.hjust = 0.5, order = 2, override.aes = 
      #                               list(shape=c(4,2,0) 
      #                               )))+
      # guides(fill = FALSE)+
      # 
      # guides(col = guide_legend(nrow = 8))+
      # 
      # scale_color_manual(values = color_pallete(n))+
      scale_shape_manual(values = c("Existing sensors" = 4, 
                                    "Log Law" = 2, 
                                    "Power Law" = 0))+ 
      theme(panel.grid.major = element_line("gray",
                                            linetype = 1),
            panel.grid.minor = element_line("gray"),
            plot.title = element_blank(),
            plot.subtitle = element_blank(),
            axis.title = element_text(size = 15, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            legend.text = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 16, hjust = 0.5),
            legend.key.size = unit(0.5, "cm"), 
            panel.background = element_rect(fill = "white",colour = "white"),
            plot.background = element_rect(fill = "white",colour = "white"),
            legend.position = "right")
  },error = function(e){
    print("create_byhour_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_diurnal_master <- function(byhour_master,
                                  max_height_sensor_name_optimal_table){
  print("create_diurnal_master")
  byhour_master %>%
    dplyr::select(c(
      hour,
      byhour_alpha_pl,
      byhour_z0_ll_capped,
      all_of(max_height_sensor_name_optimal_table)
    )) %>%
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>%
    rename("alpha_capped" = byhour_alpha_pl) %>%
    rename("z0_capped" = byhour_z0_ll_capped) %>%
    pivot_longer(c("alpha_capped", "z0_capped"),
                 names_to = "law",
                 values_to = "values") %>% 
    mutate(max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(),
           law = law %>% factor()) %>% 
    mutate_if(is.numeric, round, 4)
}


# Reprex of generate break function
generate_alpha_break_new <- function(min, max) {
  range <- max - min  # Compute the actual range between min and max
  
  # Calculate break size to divide the range into 12 parts
  brk <- range / 12
  
  # Round the min and max values to meaningful values
  max_rounded <- round(plyr::round_any(max, brk, ceiling), 3)
  min_rounded <- round(plyr::round_any(min, brk, floor), 3)
  
  # Add two extra intervals before min_rounded
  extra_breaks_before <- c(min_rounded - 2 * brk, min_rounded - brk)
  
  # Generate the sequence starting from min_rounded to max_rounded
  breaks <- round(seq(min_rounded, max_rounded, length.out = 12), 3)
  
  # Add two more intervals after max_rounded
  extra_breaks_after <- c(max_rounded + brk, max_rounded + 2 * brk)
  
  # Combine all breaks
  breaks <- c(round(extra_breaks_before, 3), breaks, round(extra_breaks_after, 3))
  
  # Update the min and max limits to include the added intervals
  min_rounded <- min(breaks)
  max_rounded <- max(breaks)
  
  # Return limits (updated min_rounded to updated max_rounded) and breaks
  return(list(c(min_rounded, max_rounded), breaks))
}


create_diurnal_plot <- function(diurnal_master,system_name,subtitle_name){

  tryCatch({
    list()
    print("create_diurnal_plot")
    
    
    all_hours_tibble <- tibble(hour = 0:23)
    diurnal_master <- all_hours_tibble %>%
      left_join(diurnal_master, by = "hour")
    
    diurnal_master <- diurnal_master %>%
      mutate(values = ifelse(is.na(values), 0, values))
    
    diurnal_master %>%
      filter(law %>% as.character() == "alpha_capped") -> diurnal_master 
    diurnal_master %>%
      select(`values`) %>% na.trim() %>% 
      min()  -> min_bar_values
    mindecimal <- decimalnumcount(as.character(min_bar_values))
    accuracymin <- 5 * (10 ** (- mindecimal)) 
    round_any(min_bar_values, accuracy = accuracymin,f = floor) -> min_bar_values
    
    
    
    diurnal_master %>%
      select(`values`) %>% na.trim() %>% 
      max()  -> max_bar_values
    maxdecimal <- decimalnumcount(as.character(max_bar_values))
    
    
    accuracymax <- 5 * (10 ** (- maxdecimal)) 
    round_any(max_bar_values, accuracy = accuracymax,f = ceiling) -> max_bar_values
    
    
    breaks <- round(abs(max_bar_values - min_bar_values)/5,max(mindecimal,maxdecimal))
    rang_1=max_bar_values-min_bar_values
    
    if(min_bar_values>0){
      0->y_min_lim
    }else{
      min_bar_values-breaks ->y_min_lim
    }
    
    diurnal_master %>% 
      filter(values <= 0.4 , values >= -0.1) -> diurnal_master1
    
    diurnal_master %>% 
      filter(values > 0.4) -> diurnal_master2
    
    diurnal_master %>% 
      filter(values < -0.1) -> diurnal_master3
    
    diurnal_master1 %>% 
      filter(values > 0) -> diurnal_master1_pos
    
    
    diurnal_master1 %>% 
      filter(values < 0) -> diurnal_master1_neg
    
    
    if(nrow(diurnal_master1)==0){
      tibble(hour = as.numeric(diurnal_master$hour[1]),
             max_ht_ws = NA %>% as.numeric(),
             max_ht_wind_speed_interval = NA %>% factor(),
             law = NA %>% factor(),
             values = NA %>% as.numeric()) -> diurnal_master1
    }
    if(nrow(diurnal_master1_pos)==0){
      tibble(hour = as.numeric(diurnal_master1$hour[1]),
             max_ht_ws = NA %>% as.numeric(),
             max_ht_wind_speed_interval = NA %>% factor(),
             law = NA %>% factor(),
             values = NA %>% as.numeric()) -> diurnal_master1_pos
    }
    if(nrow(diurnal_master1_neg)==0){
      tibble(hour = as.numeric(diurnal_master1$hour[1]),
             max_ht_ws = NA %>% as.numeric(),
             max_ht_wind_speed_interval = NA %>% factor(),
             law = NA %>% factor(),
             values = NA %>% as.numeric()) -> diurnal_master1_neg
    }
    if(nrow(diurnal_master2)==0){
      tibble(hour = as.numeric(diurnal_master$hour[1]),
             max_ht_ws = NA %>% as.numeric(),
             max_ht_wind_speed_interval = NA %>% factor(),
             law = NA %>% factor(),
             values = NA %>% as.numeric()) -> diurnal_master2
    }
    if(nrow(diurnal_master3) == 0) {
      tibble(hour = as.numeric(diurnal_master$hour[1]),
             max_ht_ws = NA %>% as.numeric(),
             max_ht_wind_speed_interval = NA %>% factor(),
             law = NA %>% factor(),
             values = NA %>% as.numeric()) -> diurnal_master3
      
      
    }
    
    breaks_list <- generate_alpha_break_new(min_bar_values,max_bar_values)
    
    if(y_min_lim < 0){
      y_min_lim <- y_min_lim-0.01
    }
    
    diurnal_master1 %>%
      ggplot(aes(x = hour,
                 y = values,
                 fill = values
      )) +
      # coord_cartesian(ylim = c(min_bar_values - breaks,max_bar_values+ breaks))+
      # scale_y_continuous(breaks = seq(min_bar_values - breaks,max_bar_values+ breaks,breaks),labels = number_format(accuracy = 0.01))+
      # scale_y_continuous(expand=c(0,0),limits=c(y_min_lim, max_bar_values + breaks),breaks =  c(generate_alpha_break_new(min_bar_values, max_bar_values)[[2]], 0.5, 0.6))+
      # scale_y_continuous(breaks = scales::pretty_breaks(10))+
      scale_y_continuous(expand=c(0,0),
                         limits=c(y_min_lim, max_bar_values + breaks+0.1),
                         breaks = generate_alpha_break(min_bar_values,max_bar_values)[[2]])+
      labs(title = system_name,
           subtitle = subtitle_name,
           y = "Power Law Shear Alpha", x = "Hour",
           fill= "Power Law\nShear Alpha\n") + 
      theme_classic(base_size = 15)+ 
      geom_col(data = diurnal_master2, width = 1, aes(x = hour, y = values), fill = "white", color = "black" ) + 
      geom_col(data = diurnal_master3, width = 1, aes(x = hour, y = values), fill = "#800080", color = "black" ) +   
      geom_col(color = "black",width = 1) + 
      scale_fill_gradientn(colours = get_color_palette(),
                           breaks=c(-0.1,0,0.1,0.2,0.3,0.4),
                           labels=c('<= -0.1',0,0.1,0.2,0.3,'>= 0.4'), 
                           guide = guide_colorbar(frame.colour = "black",
                                                  frame.linewidth = 2,
                                                  ticks.colour = "black",
                                                  barheight = 8,
                                                  ticks.linewidth = 2),
                           limits=c(-0.1,0.4)) +
      theme(plot.title = element_blank(),
            plot.subtitle = element_blank(),
            panel.background = element_rect(fill = "white",colour = "white"),
            plot.background = element_rect(fill = "white",colour = "white"),
            axis.title= element_text(face = "bold", size = 16),
            axis.text.x = element_text(face= "bold", size = 14),
            axis.text.y = element_text(face= "bold", size = 14),
            legend.title = element_text(face = "bold", size = 12),
            legend.text = element_text(face = "bold", size = 10),
            panel.grid.major.y = element_line(colour = "gray",size = 0.3),
            panel.grid.minor.y = element_line(colour = "gray",size = 0.3),
            legend.box.spacing = unit(1.5,'cm') 
      ) +
      geom_text(data = diurnal_master1_pos,aes(label=format(round(values,4),nsmall = 4), y = values),
                size= 4.5, fontface = "bold",
                angle = 90, hjust = -0.3)+
      geom_text(data = diurnal_master1_neg,aes(label=format(round(values,4),nsmall = 4), y = values),
                size= 4.5, fontface = "bold",
                angle = 90, hjust = 1.1)+
      geom_text(data = diurnal_master2,aes(label=format(round(values,4),nsmall = 4), y = values),
                size= 4.5, fontface = "bold",
                angle = 90, hjust = -0.3)+
      geom_text(data = diurnal_master3,aes(label=format(round(values,4),nsmall = 4), y = values),
                size= 4.5, fontface = "bold",
                angle = 90, hjust = 1.1)+ 
      scale_x_continuous(expand=c(0,0),breaks=seq(0,23,by=1),labels=seq(0,23,by=1)) 
    
  },error = function(e){
    print("create_diurnal_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_ts_overlay_freq_dist_plot <- function(df,input.bin,input.alpha,max_height_sensor_name_optimal_table,system_name,subtitle_name){
  tryCatch({
  print("create_ts_overlay_freq_dist_plot")
  lowlim <- sprintf('Lower Limit (%.1f)', min(input.alpha))
  highlim <- sprintf('Upper Limit (%.1f)', max(input.alpha))
  
  df %>% 
    dplyr::select(c(ts_alpha_pl_capped, ts_z0_ll_capped,
                    all_of(max_height_sensor_name_optimal_table))) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    pivot_longer(c(ts_alpha_pl_capped,
                   ts_z0_ll_capped),
                 names_to = "names",
                 values_to = "value") %>%
    mutate(
      max_ht_wind_speed_interval = factor(
        max_ht_wind_speed_interval,
        levels = c("0 - 3 m/s", "3 - 6 m/s", "6 - 9 m/s", "9 - 12 m/s", "> 12 m/s")
      )
    ) %>%
    mutate(names = names %>% 
             factor(labels = c(`ts_alpha_pl_capped` = "Power Law Shear Alpha",
                               `ts_z0_ll_capped` = "z[0]"))) %>% 
    filter(names == "Power Law Shear Alpha") %>%
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = input.bin, size = 1.5,
                  show.legend = F) + 
    labs(title = system_name,
         subtitle = subtitle_name,
         x="Power Law Shear Alpha",y="Count",
         fill = "Wind Speed for Max \nSelected Height")+
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(plot.title = element_blank(),
          plot.subtitle = element_blank(),
          axis.title = element_text(size = 20, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white")) +
    scale_x_continuous(breaks = c(min(input.alpha), -0.5, 0.0, 0.5, 1.0, max(input.alpha), 1.5, 2.0), 
                       limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(aes(xintercept = min(input.alpha),
                   colour = lowlim),
               linetype = 2, size = 1.25) +
    geom_vline(aes(xintercept =  max(input.alpha),
                   colour = highlim),
               linetype = 2, size = 1.25)+
    scale_color_manual(name = "Parameters", values =c("red","darkgreen","blue"))+
    geom_histogram(aes(x = value,
                       fill = max_ht_wind_speed_interval),
                   alpha = 0.5,
                   bins = input.bin) + 
    scale_fill_brewer(palette = "Dark2") +
    guides(color=guide_legend(override.aes=list(color = c("red","darkgreen","blue"),
                                                fill  = c("white", "white", "white"),
                                                linetype = c("dashed", "dashed", "dashed")
    ),
    keyheight = 4
    ))+
    theme_minimal() +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    theme(plot.title = element_blank(),
          plot.subtitle = element_blank(),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text.x = element_text(size = 13, face = "bold"),
          axis.text.y = element_text(size = 13, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          
          legend.text = element_text(face = "bold", size = 10),
          legend.title = element_text(face = "bold", size= 12))
  },error = function(e){
    print("create_ts_overlay_freq_dist_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_bymonth_overlay_freq_dist_plot <- function(df,input.bin,input.alpha,max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_bymonth_overlay_freq_dist_plot")
  lowlim <- sprintf('Lower Limit (%d)', min(input.alpha))
  highlim <- sprintf('Upper Limit (%.1f)', max(input.alpha))
  
  bymonth_master %>%
    dplyr::select(c(bymonth_alpha_pl_capped, 
                    bymonth_z0_ll_capped,
                    all_of(max_height_sensor_name_optimal_table))) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    pivot_longer(c(bymonth_alpha_pl_capped,
                   bymonth_z0_ll_capped),
                 names_to = "names",
                 values_to = "value") %>% 
    mutate(names = names %>% factor(labels = c(`bymonth_alpha_pl_capped` = "Alpha",
                                               `bymonth_z0_ll_capped` = "z0"))) %>% 
    filter(names == "Alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = input.bin, size = 1.5,
                  show.legend = F) + 
    labs(title ="")+
    xlab("Alpha") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(plot.title = element_text(size=24, hjust = 0.5, face = "bold"),
          axis.title = element_text(size = 20, face = "bold"),
          axis.text = element_text(size = 15, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white")) +
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(aes(xintercept = min(input.alpha),
                   colour = lowlim),
               linetype = 2, size = 1.25) +
    geom_vline(aes(xintercept =  max(input.alpha),
                   colour = highlim),
               linetype = 2, size = 1.25)+
    scale_color_manual(name = "Parameters", values =c("darkgreen","red", "blue"))+
    geom_histogram(aes(x = value,
                       fill = max_ht_wind_speed_interval),
                   alpha = 0.5,
                   bins = input.bin) + 
    scale_fill_brewer(palette = "Dark2") +
    xlab("Alpha") +
    ylab("Count") +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = "",
         fill = "Wind Speed for Max \nSelected Height") +
    theme(plot.title = element_text(size = 24,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text.x = element_text(size = 15, face = "bold"),
          axis.text.y = element_text(size = 15, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          
          legend.text = element_text(face = "bold", size = 13),
          legend.title = element_text(face = "bold", size= 15)) 
  
  },error = function(e){
    print("create_bymonth_overlay_freq_dist_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })  
}

create_byhour_overlay_freq_dist_plot <- function(df,input.bin,input.alpha,max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_byhour_overlay_freq_dist_plot")
  df %>% 
    dplyr::select(c(byhour_alpha_pl_capped, byhour_z0_ll_capped,
                    all_of(max_height_sensor_name_optimal_table))) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    pivot_longer(c(byhour_alpha_pl_capped,byhour_z0_ll_capped),
                 names_to = "names",
                 values_to = "value") %>% 
    mutate(names = names %>% 
             factor(labels = c(`byhour_alpha_pl_capped` = "Alpha", 
                               `byhour_z0_ll_capped` = "z0"))) %>% 
    
    filter(names == "Alpha") %>% 
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = input.bin, size = 1.5,
                  show.legend = F) + 
    labs(title ="")+
    xlab("Alpha") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(plot.title = element_text(size=24, hjust = 0.5, face = "bold"),
          axis.title = element_text(size = 20, face = "bold"),
          axis.text = element_text(size = 15, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white")) +
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(aes(xintercept = min(input.alpha),
                   colour = lowlim),
               linetype = 2, size = 1.25) +
    geom_vline(aes(xintercept =  max(input.alpha),
                   colour = highlim),
               linetype = 2, size = 1.25)+
    scale_color_manual(name = "Parameters", values =c("darkgreen","red", "blue"))+
    geom_histogram(aes(x = value,
                       fill = max_ht_wind_speed_interval),
                   alpha = 0.5,
                   bins = input.bin) + 
    scale_fill_brewer(palette = "Dark2") +
    xlab("Alpha") +
    ylab("Count") +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = "",
         fill = "Wind Speed for Max \nSelected Height") +
    theme(plot.title = element_text(size = 24,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text.x = element_text(size = 15, face = "bold"),
          axis.text.y = element_text(size = 15, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          
          legend.text = element_text(face = "bold", size = 13),
          legend.title = element_text(face = "bold", size= 15))
  },error = function(e){
    print("create_byhour_overlay_freq_dist_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_by_month_hour_overlay_freq_dist_plot <- function(df,ib,ia,max_height_sensor_name_optimal_tables){
  tryCatch({
  print("create_by_month_hour_overlay_freq_dist_plot")
  df %>% 
    ungroup() %>%  
    select("by_month_hour_alpha_pl","by_month_hour_z0_ll",
           all_of(max_height_sensor_name_optimal_table)) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>% 
    rename("alpha" = by_month_hour_alpha_pl) %>% 
    rename("z0" = by_month_hour_z0_ll) %>% 
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
      
    ) %>% 
    gather("names","value",1:2) %>% 
    filter(names == "alpha") %>% 
    
    ggplot() +
    geom_freqpoly(aes(x = value,
                      color = names),
                  bins = ib, size = 1.5,
                  show.legend = F) + 
    scale_color_manual(name = "Parameters",
                       values = c("darkgreen"), 
                       labels = c("alpha", "z0")) + 
    labs(title = "alpha")+
    xlab("Value") +
    ylab("Count") +
    theme_bw(base_size = 8) + 
    theme(panel.grid = element_line(linetype = 2))+
    theme(
      plot.title = element_text(size=20, hjust = 0.5),
      plot.subtitle = element_text(size = 15,
                                   hjust = 0.5),
      axis.title = element_text(size = 18, face = "bold"),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      axis.text = element_text(size = 18, face = "bold"),
      legend.title = element_blank(),
      strip.text.x = element_text(size = 28, face = "bold")) + 
    scale_x_continuous(limits = NULL) +
    scale_y_continuous(limits = NULL) +
    geom_vline(xintercept = c(ia),
               colour = "darkgreen",
               linetype = 2, size = 1.25) +
    geom_histogram(aes(x = value,
                       fill = max_ht_wind_speed_interval),
                   alpha = 0.5,
                   show.legend = F,
                   bins = ib) + 
    scale_fill_brewer(palette = "Dark2") +
    facet_wrap(~names, scales = "free",
               labeller = label_value) + 
    xlab(expression(bold("Value"))) +
    ylab(expression(bold("Count"))) +
    theme_bw(base_size = 8) +
    theme(panel.grid = element_line("gray",
                                    linetype = 1)) +
    labs(title = "",
         fill = "Wind Speed for Max \nSelected Height") +
    theme(plot.title = element_text(size = 25,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 18, face = "bold"),
          axis.text = element_text(size = 18, face = "bold"),
          strip.text = element_text(size = 28, face = "bold"),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          legend.text = element_text(face = "bold", size = 14),
          legend.title = element_blank())
  },error = function(e){
    print("create_by_month_hour_overlay_freq_dist_plot failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

get_precompute_status <- function(browse.filename, input.windsensor){
  print("get_precompute_status")
  jsonlite::fromJSON(httr::content(POST(
    "http://139.59.34.238/windshear_api_test/precompute_status_list",
    body = rjson::toJSON(list(data = browse.filename, 
                              sensor = input.windsensor %>% parse_number())),
    encode = "raw"),
    as = "text",
    type = "text/html; charset=utf-8")) 
}

create_alpha_z0_master  <- function(by_month_hour_master){
  print("create_alpha_z0_master")
  by_month_hour_master %>% 
    select(c(
      month,
      hour,
      by_month_hour_alpha_pl,
      by_month_hour_alpha_pl_capped,
      by_month_hour_z0_ll,
      by_month_hour_z0_ll_capped
    )
    ) %>%
    rename(
      "alpha" = by_month_hour_alpha_pl,
      "alpha_capped" = by_month_hour_alpha_pl_capped,
      "z0" = by_month_hour_z0_ll,
      "z0_capped" = by_month_hour_z0_ll_capped,
      "Month" = month,
      "Hour" = hour
    ) %>% 
    mutate(Hour = Hour %>% factor()) %>% 
    mutate_if(is.numeric, round, 3)
}

tts = strftime(
  seq(
    from=as.POSIXct("2012-1-1 23","%Y-%m-%d %H", tz="UTC"),
    to=as.POSIXct("2012-1-2 23", "%Y-%m-%d %H", tz="UTC"),
    by="hour"), 
  format = "%H:%M")
hours = paste(tts[1:24],tts[2:25], sep = "-")

create_matrix_alpha <- function(alpha_z0_master,available_month_name,available_hour_name){
  print("create_matrix_alpha")
  alpha_z0_master %>% 
    filter(Month %in% c(available_month_name%>%
                          as.character())) %>% 
    filter(Hour %in% c(available_hour_name %>% 
                         as.character())) %>% 
    select(c(Month,Hour,alpha)) %>% 
    spread(Month,alpha) %>% 
    mutate(Hour = hours[Hour]) -> a
  brks <- quantile(a %>% select(-Hour), probs = seq(0, 1, .05), na.rm = TRUE)
  clrs <- round(seq(255, 40, length.out = length(brks) + 1), 0) %>%
    {paste0("rgb(", ., ",", .,",255)")}
  datatable(a,
            filter = 'top',
            class = 'cell-border stripe display nowrap',
            rownames = F,
            
            options = list(pageLength = 25,
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-left', targets = "_all")),
                           columnDefs = list(list(width = '40px', targets = "_all")),
                           autoWidth = FALSE)
  ) %>% 
    formatStyle(fontSize = "8pt", "Hour", 
                fontWeight = 'bold',
                fontFamily="Verdana",
                lineHeight = '80%',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "8pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                fontFamily="Verdana",
                lineHeight = '80%',
                backgroundSize = '98% 80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "8pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                lineHeight = '80%',
                fontFamily="Verdana",
                fontWeight = 'bold',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
}

create_matrix_alpha_capped <- function(alpha_z0_master,available_month_name,available_hour_name){
  print("create_matrix_alpha_capped")
  alpha_z0_master %>% 
    filter(Month %in% c(available_month_name%>%
                          as.character())) %>% 
    filter(Hour %in% c(available_hour_name %>% 
                         as.character())) %>% 
    select(c(Month,Hour,alpha_capped)) %>% 
    spread(Month,alpha_capped) -> a 
  brks <- quantile(a %>% select(-Hour), probs = seq(0, 1, .05), na.rm = TRUE)
  clrs <- round(seq(255, 40, length.out = length(brks) + 1), 0) %>%
    {paste0("rgb(", ., ",", .,",255)")}
  datatable(a,
            filter = 'top',
            class = 'cell-border stripe',
            rownames = F,
            options = list(pageLength = 25, 
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-left', targets = "_all")),
                           columnDefs = list(list(width = '40px', targets = "_all")),
                           autoWidth = FALSE)
  ) %>% 
    formatStyle(fontSize = "8pt", "Hour",
                fontWeight = 'bold',
                fontFamily="Verdana",
                lineHeight = '80%',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "8pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                fontFamily="Verdana",
                lineHeight = '80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "8pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                fontFamily="Verdana",
                lineHeight = '80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
}

create_matrix_z0 <- function(alpha_z0_master,available_month_name,available_hour_name){
  print("create_matrix_z0")
  alpha_z0_master %>% 
    filter(Month %in% c(available_month_name%>% 
                          as.character())) %>% 
    filter(Hour %in% c(available_hour_name %>% 
                         as.character())) %>% 
    select(c(Month,Hour,z0)) %>% 
    spread(Month,z0) -> a
  datatable(a,
            filter = 'top',
            class = 'cell-border stripe',
            rownames = F,
            options = list(pageLength = 25, 
                           autoWidth = TRUE)
  ) %>% 
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'lightblue',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'pink',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
}

create_matrix_z0_capped <- function(alpha_z0_master,available_month_name,available_hour_name){
  print("create_matrix_z0_capped")
  alpha_z0_master %>% 
    filter(Month %in% c(available_month_name%>% 
                          as.character())) %>% 
    filter(Hour %in% c(available_hour_name %>% 
                         as.character())) %>% 
    select(c(Month,Hour,z0_capped)) %>% 
    spread(Month,z0_capped) -> a
  datatable(a,
            filter = 'top',
            class = 'cell-border stripe',
            rownames = F,
            options = list(pageLength = 25, 
                           autoWidth = TRUE)
  ) %>% 
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'lightblue',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'pink',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
}

create_bydirection_diurnal_master <- function(bydirection_master,
                                              max_height_sensor_name_optimal_table){
  print("create_bydirection_diurnal_master")
  bydirection_master %>%
    dplyr::select(c(
      direction,
      bydirection_alpha_pl,
      bydirection_z0_ll_capped,
      all_of(max_height_sensor_name_optimal_table)
    )) %>%
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>%
    rename("alpha_capped" = bydirection_alpha_pl) %>%
    rename("z0_capped" = bydirection_z0_ll_capped) %>%
    pivot_longer(c("alpha_capped", "z0_capped"),
                 names_to = "law",
                 values_to = "values") %>% 
    mutate(max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(),
           law = law %>% factor()) %>% 
    mutate_if(is.numeric, round, 4)
}

create_bydirection_diurnal_plot <- function(bydirection_diurnal_master,system_name,subtitle_name){
  tryCatch(
    {
      print("create_bydirection_diurnal_plot")
      
      c(c("N","NNE","NE","ENE","E","ESE",
          "SE","SSE","S","SSW","SW","WSW",
          "W","WNW","NW","NNW")) %>%
        factor(levels = c("N","NNE","NE","ENE","E","ESE",
                          "SE","SSE","S","SSW","SW","WSW",
                          "W","WNW","NW","NNW")) %>%
        enframe(value = "direction") %>% 
        mutate(alpha_capped = 0) %>% 
        dplyr::select(-1) -> dir_df
      
      bydirection_diurnal_master %>% 
        filter(law %>% as.character() == "alpha_capped") %>% 
        mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                           "SE","SSE","S","SSW","SW","WSW",
                                                           "W","WNW","NW","NNW"))) %>% 
        bind_rows(dir_df) -> bind_df
      bind_df %>%
        select(values) %>% na.trim() %>% 
        min() -> min_bar_values
      round_any(min_bar_values, accuracy = 0.002,f = floor) -> min_bar_values
      
      bind_df %>%
        select(values) %>% na.trim() %>% 
        max()  -> max_bar_values
      round_any(max_bar_values, accuracy = 0.002,f = ceiling) -> max_bar_values
      
      if(max_bar_values == min_bar_values){
        breaks <- abs(max_bar_values)/2
      } else {
        breaks <- abs(max_bar_values - min_bar_values)/4
      }
      # 
      # breaks <- round(abs(max_bar_values - min_bar_values)/4,max(mindecimal,maxdecimal))
      # 
      bind_df %>% 
        filter((values <= 0.4) & (values >= -0.1)) -> bind_df1
      bind_df1 %>% 
        filter((values >= 0)) -> bind_df1_pos
      bind_df1 %>% 
        filter((values < 0)) -> bind_df1_neg
      
      
      bind_df %>% 
        filter(values > 0.4) -> bind_df2
      
      
      bind_df %>% 
        filter(values < -0.1) -> bind_df3
      
      if(nrow(bind_df1) == 0) {
        tibble(direction = as.character(bind_df$direction[1]) %>% factor(),
               max_ht_ws = NA %>% as.numeric(),
               max_ht_wind_speed_interval = NA %>% factor(),
               law = NA %>% factor(),
               values = NA %>% as.numeric(),
               alpha_capped =  NA %>% as.numeric()) -> bind_df1
      }
      
      if(nrow(bind_df1_pos) == 0) {
        tibble(direction = as.character(bind_df1$direction[1]) %>% factor(),
               max_ht_ws = NA %>% as.numeric(),
               max_ht_wind_speed_interval = NA %>% factor(),
               law = NA %>% factor(),
               values = NA %>% as.numeric(),
               alpha_capped =  NA %>% as.numeric()) -> bind_df1_pos
      }
      if(nrow(bind_df1_neg) == 0) {
        tibble(direction = as.character(bind_df1$direction[1]) %>% factor(),
               max_ht_ws = NA %>% as.numeric(),
               max_ht_wind_speed_interval = NA %>% factor(),
               law = NA %>% factor(),
               values = NA %>% as.numeric(),
               alpha_capped =  NA %>% as.numeric()) -> bind_df1_neg
      }
      
      if(nrow(bind_df2) == 0) {
        tibble(direction = as.character(bind_df$direction[1]) %>% factor(),
               max_ht_ws = NA %>% as.numeric(),
               max_ht_wind_speed_interval = NA %>% factor(),
               law = NA %>% factor(),
               values = NA %>% as.numeric(),
               alpha_capped =  NA %>% as.numeric()) -> bind_df2
      }
      
      if(nrow(bind_df3) == 0) {
        tibble(direction = as.character(bind_df$direction[1]) %>% factor(),
               max_ht_ws = NA %>% as.numeric(),
               max_ht_wind_speed_interval = NA %>% factor(),
               law = NA %>% factor(),
               values = NA %>% as.numeric(),
               alpha_capped =  NA %>% as.numeric()) -> bind_df3
      }
      
      compass_levels <- c("N","NNE","NE","ENE","E","ESE",
                        "SE","SSE","S","SSW","SW","WSW",
                        "W","WNW","NW","NNW")
      
      bind_df1 %>%
        bind_rows(dir_df) %>%
        ggplot(aes(x = direction,
                   y = values,
                   fill=values )) +
        labs(title = system_name,
             subtitle = subtitle_name,
             y = "Power Law Shear Alpha", x = "Direction",
             fill="Power Law\nShear Alpha\n") + 
        theme_classic(base_size = 15)+ 
       
        geom_col(color = "black")+
        coord_cartesian(ylim = c(min_bar_values-breaks,max_bar_values+breaks+0.01))+
        #scale_y_continuous(breaks=seq(min_bar_values-breaks,max_bar_values+breaks,breaks))+
        scale_y_continuous(expand = c(0,0), breaks = generate_alpha_break(min_bar_values,max_bar_values)[[2]])+
        # scale_y_continuous(breaks = scales::pretty_breaks(10))+
        geom_col(data = bind_df2, aes(x = direction, y = values), fill = "white", color = "black" ) + 
        geom_col(data = bind_df3, aes(x = direction, y = values), fill = "#800080", color = "black" ) + 
        scale_x_discrete(limits = compass_levels)+
        scale_fill_gradientn(colours = get_color_palette(),
                             breaks=c(-0.1,0,0.1,0.2,0.3,0.4),
                             labels=c('<= -0.1',0,0.1,0.2,0.3,'>= 0.4'),
                             guide = guide_colorbar(frame.colour = "black",
                                                    frame.linewidth = 2,
                                                    ticks.colour = "black",
                                                    barheight = 8,
                                                    ticks.linewidth = 2),
                             limits=c(-0.1,0.4)) +
        theme(plot.title = element_blank(),
              plot.subtitle = element_blank(),
              axis.title= element_text(face = "bold", size= 16),
              axis.text.x= element_text(face = "bold", size= 13),
              axis.text.y= element_text(face = "bold", size= 13),
              legend.title = element_text(face = "bold", size = 12),
              legend.text = element_text(face = "bold", size = 10),
              panel.background = element_rect(fill = "white",colour = "white"),
              plot.background = element_rect(fill = "white",colour = "white"),
              panel.grid.minor.y = element_line(colour = "gray", size = 0.3),
              panel.grid.major.y = element_line(colour = "gray", size = 0.3)
              
        ) +
        geom_text(data = bind_df1_pos ,aes(label=format(round(values,4),nsmall = 4), y = values ),
                  size= 4, fontface = "bold",
                  nudge_y = breaks/8)+
        geom_text(data = bind_df1_neg ,aes(label=format(round(values,4),nsmall = 4), y = values ),
                  size= 4, fontface = "bold",
                  nudge_y = -breaks/8)+
        geom_text(data = bind_df2 ,aes(label=format(round(values,4),nsmall = 4), y = values ),
                  size= 4, fontface = "bold",
                  nudge_y = breaks/8)+
        geom_text(data = bind_df3 ,aes(label=format(round(values,4),nsmall = 4), y = values ),
                  size= 4, fontface = "bold",
                  nudge_y = -breaks/8)
    },
    error = function(e) {
      print("create_bydirection_diurnal_plot failed")
      ggplot() +
        labs(title = "Something went wrong")
    }
  )
}

create_ridge_plot_selected_bydirection <-
  function(ts_master,winddata_mean,ib, input.bydirection_select){
    tryCatch({
    print("create_ridge_plot_selected_bydirection")
    winddata_mean %>% 
      dplyr::select(-c(date_time,
                       time_window_id)) %>%  
      rename("WD" = all_of(starts_with("WD"))) %>% 
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          TRUE     ~ "NA"
        )
      ) %>% group_by(direction) %>% mutate(direction = as.factor(direction)) -> a
    
    ts_master %>% 
      select(c( ts_alpha_pl_capped,
                max_height_sensor_name_optimal_table,
                ts_z0_ll_capped)) %>% 
      left_join(a %>% 
                  select(c(direction, 
                           max_height_sensor_name_optimal_table)),
                by=max_height_sensor_name_optimal_table) %>% select(-c(max_height_sensor_name_optimal_table)) %>% 
      filter(direction %in% input.bydirection_select) %>% 
      rename("alpha" = "ts_alpha_pl_capped",
             "z0" = "ts_z0_ll_capped")  %>%
      gather("method", "value", 1:2) %>% 
      ggplot() +
      geom_density_ridges2(
        aes(
          x = value,
          y = direction,
          fill = direction),
        alpha = 0.1,
        show.legend = FALSE,
        stat = "binline",
        bins = ib,
        scale = 2.2
      ) +
      facet_wrap( ~ method, scales = 'free') +
      theme(
        plot.title = element_text(
          size = 25,
          hjust = 0.5,
          face = "bold"
        ),
        axis.title = element_text(size = 15, face = "bold"),
        panel.background = element_rect(fill = "white",colour = "white"),
        plot.background = element_rect(fill = "white",colour = "white"),
        axis.text = element_text(size = 13, face = "bold"),
        strip.text.x = element_text(size = 17, face = "bold")
      )
    },error = function(e){
      print("create_ridge_plot_selected_bydirection failed")
      cat("ERROR :",conditionMessage(e), "\n")
      
      no_data_plot()
    })
  }

create_ridge_plot_selected_bydirection_max_ht <- function(ts_master,
                                                          winddata_mean,
                                                          input.bin, 
                                                          input.bydirection_select,
                                                          max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_ridge_plot_selected_bydirection_max_ht")
  winddata_mean %>% 
    dplyr::select(-c(date_time,
                     time_window_id)) %>%  
    rename("WD" = all_of(starts_with("WD"))) %>% 
    mutate(
      direction = case_when(
        WD >= 0 & WD < 11.25 ~ "N",
        WD >= 11.25 & WD < 33.75 ~ "NNE",
        WD >= 33.75 & WD < 56.25 ~ "NE",
        WD >= 56.25 & WD < 78.75 ~ "ENE",
        WD >= 78.75 & WD < 101.25 ~ "E",
        WD >= 101.25 & WD < 123.75 ~ "ESE",
        WD >= 123.75 & WD < 146.25 ~ "SE",
        WD >= 146.25 & WD < 168.75 ~ "SSE",
        WD >= 168.75 & WD < 191.25 ~ "S",
        WD >= 191.25 & WD < 213.75 ~ "SSW",
        WD >= 213.75 & WD < 236.25 ~ "SW",
        WD >= 236.25 & WD < 258.75 ~ "WSW",
        WD >= 258.75 & WD < 281.25 ~ "W",
        WD >= 281.25 & WD < 303.75 ~ "WNW",
        WD >= 303.75 & WD < 326.25 ~ "NW",
        WD >= 326.25 & WD < 348.75 ~ "NNW",
        WD >= 348.75 & WD <= 360 ~ "N",
        TRUE     ~ "NA"
      )
    ) %>% group_by(direction) %>% mutate(direction = as.factor(direction)) -> a
  
  
  ts_master %>% 
    select(c( ts_alpha_pl_capped,
              max_height_sensor_name_optimal_table,
              ts_z0_ll_capped)) %>% 
    left_join(a %>% 
                select(c(direction, 
                         max_height_sensor_name_optimal_table)),
              by=max_height_sensor_name_optimal_table) %>%  
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    select(-c(max_ht_ws)) %>% 
    filter(direction %in% input.bydirection_select) %>% 
    rename("alpha" = "ts_alpha_pl_capped",
           "z0" = "ts_z0_ll_capped")  %>%
    gather("method", "value", 1:2) %>% 
    ggplot() +
    geom_density_ridges2(
      aes(
        x = value,
        y = direction,
        fill = max_ht_wind_speed_interval
      ),
      alpha = 0.6,
      stat = "binline",
      bins = input.bin,
      scale = 2.2
    ) +
    facet_wrap( ~ method, scales = 'free') +
    theme(
      plot.title = element_text(
        size = 25,
        hjust = 0.5,
        face = "bold"
      ),
      axis.title = element_text(size = 15, face = "bold"),
      axis.text = element_text(size = 13, face = "bold"),
      legend.title = element_blank(),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      strip.text.x = element_text(size = 17, face = "bold")
    )
  },error = function(e){
    print("create_ridge_plot_selected_bydirection_max_ht failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

get_available_month <- function(winddata_mean){
  print("get_available_month")
  winddata_mean %>% 
    select(-contains("WD")) %>% 
    mutate(month = date_time %>% 
             lubridate::month(label = TRUE)) %>% 
    dplyr::select(month) %>% unique()
}

get_available_hour <- function(winddata_mean){
  print("get_available_hour")
  winddata_mean %>% 
    select(-contains("WD")) %>% 
    mutate(hour = date_time %>% hour()) %>% 
    dplyr::select(hour) %>% unique()
}

get_available_direction <- function(winddata_mean){
  print("get_available_direction")
  winddata_mean %>% 
    dplyr::select(-c(date_time,
                     time_window_id)) %>%  
    mutate(
      direction = case_when(
        WD >= 0 & WD < 11.25 ~ "N",
        WD >= 11.25 & WD < 33.75 ~ "NNE",
        WD >= 33.75 & WD < 56.25 ~ "NE",
        WD >= 56.25 & WD < 78.75 ~ "ENE",
        WD >= 78.75 & WD < 101.25 ~ "E",
        WD >= 101.25 & WD < 123.75 ~ "ESE",
        WD >= 123.75 & WD < 146.25 ~ "SE",
        WD >= 146.25 & WD < 168.75 ~ "SSE",
        WD >= 168.75 & WD < 191.25 ~ "S",
        WD >= 191.25 & WD < 213.75 ~ "SSW",
        WD >= 213.75 & WD < 236.25 ~ "SW",
        WD >= 236.25 & WD < 258.75 ~ "WSW",
        WD >= 258.75 & WD < 281.25 ~ "W",
        WD >= 281.25 & WD < 303.75 ~ "WNW",
        WD >= 303.75 & WD < 326.25 ~ "NW",
        WD >= 326.25 & WD < 348.75 ~ "NNW",
        WD >= 348.75 & WD <= 360 ~ "N",
        TRUE     ~ "NA"
      )
    ) %>% mutate(direction = as.factor(direction)) %>% 
    select(direction) %>% 
    unique() %>%pull(direction)
}

get_direction_threshold_table <- function(winddata_mean0,input.windsensor){
  print("get_direction_threshold_table")
  
  c("N","NNE","NE","ENE","E","ESE",
    "SE","SSE","S","SSW","SW","WSW",
    "W","WNW","NW","NNW") -> direction1_levels
  
  winddata_mean0 %>% 
    select(-c(date_time)) %>% 
    rename("WD" = all_of(starts_with("wd"))) %>% 
    mutate(
      direction = case_when(
        WD >= 0 & WD < 11.25 ~ "N",
        WD >= 11.25 & WD < 33.75 ~ "NNE",
        WD >= 33.75 & WD < 56.25 ~ "NE",
        WD >= 56.25 & WD < 78.75 ~ "ENE",
        WD >= 78.75 & WD < 101.25 ~ "E",
        WD >= 101.25 & WD < 123.75 ~ "ESE",
        WD >= 123.75 & WD < 146.25 ~ "SE",
        WD >= 146.25 & WD < 168.75 ~ "SSE",
        WD >= 168.75 & WD < 191.25 ~ "S",
        WD >= 191.25 & WD < 213.75 ~ "SSW",
        WD >= 213.75 & WD < 236.25 ~ "SW",
        WD >= 236.25 & WD < 258.75 ~ "WSW",
        WD >= 258.75 & WD < 281.25 ~ "W",
        WD >= 281.25 & WD < 303.75 ~ "WNW",
        WD >= 303.75 & WD < 326.25 ~ "NW",
        WD >= 326.25 & WD < 348.75 ~ "NNW",
        WD >= 348.75 & WD <= 360 ~ "N",
        TRUE     ~ "NA"
      )
    ) %>% group_by(direction) %>% mutate(direction = factor(direction, levels = direction1_levels)) %>% 
    select(-c(WD)) %>% 
    pivot_longer(-c(direction), 
                 names_to = "sensor", 
                 values_to = "ws") %>% 
    separate(sensor, 
             into = c("c1","ht","stat","m","s"), 
             sep = "_", 
             convert = TRUE) %>%
    dplyr::select(-c(c1,stat,m,s)) -> wd_direction
  wd_direction %>% 
    count() %>% 
    rename("total" = n) %>% 
    left_join(wd_direction %>% 
                drop_na()  %>% 
                count() %>% 
                rename("actual" = n),
              by = "direction") %>% 
    mutate(available = actual/total)  
}

get_direction_threshold <- function(direction_threshold_table,input.threshold){
  print("get_direction_threshold")
  direction_threshold_table %>% 
    filter(available >= (input.threshold/100))
}

get_month_threshold_table <- function(winddata_mean0 ,input.windsensor){
  
  print("get_month_threshold_table")
  winddata_mean0 %>% 
    dplyr::select(c(date_time, all_of(input.windsensor))) %>% 
    arrange(date_time) %>%
    mutate(month = date_time %>% 
             lubridate::month(label = TRUE)) %>%
    dplyr::select(-c(date_time)) %>% 
    mutate(month = as.factor(month)) %>%  
    group_by(month) %>% 
    pivot_longer(-c(month), 
                 names_to = "sensor", 
                 values_to = "ws") %>% 
    separate(sensor, 
             into = c("c1","ht","stat","m","s"), 
             sep = "_", 
             convert = TRUE) %>%
    dplyr::select(-c(c1,stat,m,s)) -> wd_month 
  wd_month %>% 
    count() %>% 
    rename("total" = n) %>% 
    left_join(wd_month %>% 
                drop_na()  %>% 
                count() %>% 
                rename("actual" = n),
              by = "month") %>% 
    mutate(available = actual/total)
  
}

get_month_threshold <- function(month_threshold_table,input.threshold){
  print("get_month_threshold")
  month_threshold_table %>% 
    filter(available >= (input.threshold/100))
}

get_hour_threshold_table<- function(winddata_mean0,input.windsensor,
                                    input.threshold){
  print("get_hour_threshold_table")
  winddata_mean0 %>% 
    dplyr::select(c(date_time, all_of(input.windsensor))) %>% 
    arrange(date_time) %>%
    mutate(hour = date_time %>% hour()) %>% 
    dplyr::select(-c(date_time)) %>% 
    mutate(hour = as.factor(hour)) %>%  
    group_by(hour) %>% 
    pivot_longer(-c(hour), 
                 names_to = "sensor", 
                 values_to = "ws") %>% 
    separate(sensor, 
             into = c("c1","ht","stat","m","s"), 
             sep = "_", 
             convert = TRUE) %>%
    dplyr::select(-c(c1,stat,m,s)) -> wd_hour
  wd_hour %>% 
    count() %>% 
    rename("total" = n) %>% 
    left_join(wd_hour %>% drop_na() %>% count() %>% rename("actual" = n),
              by = "hour") %>% 
    mutate(available = actual/total) 
}

get_hour_threshold <- function(hour_threshold_table,input.threshold){
  print("get_hour_threshold")
  hour_threshold_table %>%
    filter(available >= (input.threshold/100)) %>% 
    pull(hour)
}

get_month_hour_threshold_table <- function(winddata_mean0,input.windsensor){
  print("get_month_hour_threshold_table")
  winddata_mean0 %>% 
    dplyr::select(c(date_time, all_of(input.windsensor))) %>% 
    arrange(date_time) %>%
    mutate(hour = date_time %>% hour()) %>% 
    mutate(month = date_time %>% lubridate::month(label=TRUE)) %>% 
    dplyr::select(-c(date_time)) %>%
    mutate(hour = as.factor(hour)) %>% 
    mutate(month = as.factor(month)) %>% 
    group_by(month,hour) %>% 
    pivot_longer(-c(hour,month), 
                 names_to = "sensor", 
                 values_to = "ws") %>% 
    separate(sensor, 
             into = c("c1","ht","stat","m","s"), 
             sep = "_", 
             convert = TRUE) %>%
    dplyr::select(-c(c1,stat,m,s)) -> wd_month_hour
  wd_month_hour %>% 
    count() %>% 
    rename("total" = n) %>% 
    left_join(wd_month_hour %>% 
                drop_na() %>% 
                count() %>% 
                rename("actual" = n),
              by = c("month","hour")) %>% 
    mutate(available = actual/total)
}

get_month_hour_threshold <- function(month_hour_threshold_table,input.threshold){
  print("get_month_hour_threshold")
  month_hour_threshold_table %>% 
    filter(available >= (input.threshold/100)) %>% 
    select(c(month,hour)) 
}

create_grid_plot_selected_bymonth_max_ht <-function(ts_master,input.bin,input.alpha,
                                                    input.bymonth_select,
                                                    max_height_sensor_name_optimal_table,system_name,subtitle_name) {
  tryCatch({
  print("create_grid_plot_selected_bymonth_max_ht")
  lowlim <- sprintf('Lower Limit (%.1f)', min(input.alpha))
  highlim <- sprintf('Upper Limit (%.1f)', max(input.alpha))
  
  ts_master %>%
    dplyr::select(c(
      date_time,
      ts_alpha_pl_capped,
      all_of(max_height_sensor_name_optimal_table)
    )) %>%
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>%
    mutate(Month = date_time %>%
             lubridate::month(label = TRUE)) %>%
    dplyr::select(-c(date_time)) %>%
    filter(Month %in% input.bymonth_select) %>%
    rename("alpha" = "ts_alpha_pl_capped") %>%
    arrange(max_ht_ws)  %>%
    mutate(
      max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(levels = c("0 - 3 m/s", "3 - 6 m/s", "6 - 9 m/s", "9 - 12 m/s", "> 12 m/s")),
      Month = Month %>% factor()
    ) -> df 
  n <- length(unique(df$Month))
  ncol0 <- function(x){
    print("ncol0")
    if(n > 9 & n <= 16)
    {4}
    else if(n > 4 & n <= 9){3}
    else {NULL}
  }
  nrow0 <- function(x){
    print("nrow0")
    if(n <= 4) {2}
    else if (n > 4 & n <= 9) {3}
    else if (n > 9 & n <= 16) {4}
    else {6}
  } 
  df %>%
    ggplot() +
    geom_histogram(aes(x = alpha,
                       fill = max_ht_wind_speed_interval),
                   bins = input.bin,
                   size = 1.5) +
    labs(title = system_name,
         subtitle = subtitle_name,
         x="Power Law Shear Alpha",
         y="Count",
         fill = "Wind Speed for Max \nSelected Height")+
    
    scale_fill_brewer(palette = "Dark2") +
    facet_wrap(~Month, ncol = ncol0(),
               nrow = nrow0(),
               scales = 'free', labeller = label_both) +
    coord_cartesian(xlim = c(-1,1.5))+
    scale_x_continuous(expand = c(0,0)) +
    scale_y_continuous(expand = c(0,0)) +
    theme_minimal() +
    geom_vline(aes(xintercept = min(input.alpha),
                   colour = lowlim),
               linetype = 2, size = 1.25) +
    geom_vline(aes(xintercept =  max(input.alpha),
                   colour = highlim),
               linetype = 2, size = 1.25)+
    scale_color_manual(name = "Parameters", values =c("red","blue")) +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      axis.title = element_text(size = 16,
                                face = "bold"),
      legend.title = element_text(face = "bold", size= 20),
      legend.text = element_text(face = "bold", size = 16),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      axis.text.x = element_text(size = 13, face = "bold"), 
      axis.text.y = element_text(size = 13, face = "bold"),  
      strip.text = element_text(size = 15,hjust = 0, face = "bold"),
      panel.spacing = unit(2, "lines")
    ) +
    
    
    guides(color=guide_legend(override.aes=list(color = c("red", "blue"),
                                                fill  = c("white", "white"),
                                                linetype = c("dashed", "dashed")
    ),
    keyheight = 4
    ))
  
  },error = function(e){
    print("create_grid_plot_selected_bymonth_max_ht failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
}

create_grid_plot_selected_byhour_max_ht <-function(ts_master,input.bin,input.alpha,
                                                   input.byhour_select,
                                                   max_height_sensor_name_optimal_table,system_name,subtitle_name) {
  tryCatch({
  print("create_grid_plot_selected_byhour_max_ht")
  
  lowlim <- sprintf('Lower Limit (%.1f)',min(input.alpha))
  highlim <- sprintf('Upper Limit (%.1f)',max(input.alpha))
  
  
  ts_master %>% 
    dplyr::select(c(
      date_time,
      ts_alpha_pl_capped,
      all_of(max_height_sensor_name_optimal_table)
    )) %>%
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>%
    mutate(hour = date_time %>% hour()) %>%
    dplyr::select(-c(date_time)) %>%
    rename("alpha" = "ts_alpha_pl_capped") %>%
    filter(hour %in% input.byhour_select) %>%
    arrange(max_ht_ws) %>%
    mutate(
      max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(levels = c("0 - 3 m/s", "3 - 6 m/s", "6 - 9 m/s", "9 - 12 m/s", "> 12 m/s")),
      Hour = hour %>% factor()
    ) -> df 
  n <- length(unique(df$Hour))
  ncol0 <- function(x){
    print("ncol0")
    if(n > 9 & n <= 24)
    {4}
    else if(n > 4 & n <= 9){3}
    else {NULL}
  }
  nrow0 <- function(x){
    print("nrow0")
    if(n <= 4) {2}
    else if (n > 4 & n <= 9) {3}
    else if (n > 9 & n <= 16) {4}
    else {6}
  }
  
  #df %>% count(max_ht_wind_speed_interval) %>%  as_tibble() -> df1
  
  df %>% 
    ggplot() +
    geom_histogram(aes(x = alpha,
                       fill = max_ht_wind_speed_interval),
                   bins = input.bin,
                   size = 1.5) +
    coord_cartesian(xlim = c(min(input.alpha),max(input.alpha)))+
    scale_x_continuous(expand = c(0,0)) +
    scale_y_continuous(expand = c(0,0)) +
    labs(title = "",x="Power Law Shear Alpha",y="Count",
         fill = "Wind Speed for Max \nSelected Height")+
    scale_fill_brewer(palette = "Dark2") +
    facet_wrap(~Hour, ncol = ncol0(),
               nrow = nrow0(),
               scales = 'free',labeller = label_both) +
    labs(title = system_name,
         subtitle = subtitle_name,
         y = "Count", x = "Power Law Shear Alpha") +
    geom_vline(aes(xintercept = min(input.alpha),
                   color=lowlim),
               alpha=0.8,
               linetype = 2,
               size=1.25,)+
    geom_vline(aes(xintercept = max(input.alpha),
                   color=highlim),
               alpha=0.8,
               linetype = 2,
               size=1.25) +
    guides(color=guide_legend(override.aes=list(color = c("red", "blue"),
                                                fill  = c("white", "white"),
                                                linetype = c("dashed", "dashed")
    ),
    keyheight = 4
    )) +
    scale_color_manual(name = "Parameters", values =c("red","blue")) +
    theme_minimal() +
    theme(
      axis.title = element_text(size = 16,
                                face = "bold"),
      legend.title = element_text(face = "bold", size= 18),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      legend.text = element_text(face = "bold", size = 15),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      axis.text.x = element_text(face = "bold", size = 13),
      axis.text.y = element_text(face = "bold", size = 13),
      strip.text = element_text(size = 15, hjust = 0, face = "bold"),
      axis.line.x = element_line(color="black", size = 0.3),
      axis.line.y = element_line(color="black", size = 0.3),
      panel.spacing = unit(2, "lines")) -> ridge_hour_plot
  
  
  ggplot_build(ridge_hour_plot) -> ggp
  ggp$layout$panel_params[[1]]$y.sec$breaks -> ylabs
  na.omit(ylabs) -> ylabs
  if(!nrow(df) %in% ylabs) {
    ylabs[length(ylabs) + 1] <- nrow(df)
  }
  ggp$layout$panel_params[[1]]$x.sec$breaks -> xlabs
  na.omit(xlabs) -> xlabs
  if(!max(input.alpha) %in% xlabs) {
    xlabs[length(xlabs) + 1] <- max(input.alpha)
  }
  
  ridge_hour_plot +
    scale_x_continuous(
      # breaks = xlabs,
      breaks = seq(min(input.alpha), max(input.alpha), length.out = 5),
      # labels = xlabs,
      labels = function(x) sprintf("%.1f", x)
    ) +
    scale_y_continuous(breaks = ylabs,
                       labels = ylabs) -> ridge_hour_plot
  
  ridge_hour_plot
  },error = function(e){
    print("create_grid_plot_selected_byhour_max_ht failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_grid_plot_selected_bydirection_max_ht <- function(ts_master,
                                                         winddata_mean,input.alpha,
                                                         input.bin, 
                                                         input.bydirection_select,
                                                         max_height_sensor_name_optimal_table,system_name,subtitle_name){
  
  tryCatch({
    print("create_grid_plot_selected_bydirection_max_ht")
    
    lowlim <- sprintf('Lower Limit (%.1f)',min(input.alpha))
    highlim <- sprintf('Upper Limit (%.1f)',max(input.alpha))
    
    c("N","NNE","NE","ENE","E","ESE",
      "SE","SSE","S","SSW","SW","WSW",
      "W","WNW","NW","NNW") -> direction_levels
    
    winddata_mean %>% 
      dplyr::select(-c(date_time)) %>%  
      rename("WD" = all_of(starts_with("WD"))) %>% 
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>% group_by(direction) %>% mutate(direction = factor(direction, levels = direction_levels)) -> a 
    a %>% as.tibble() -> a 
    
    ts_master %>% 
      select(c(  max_height_sensor_name_optimal_table,
                 ts_alpha_pl_capped,
                 time_window_id))  %>% 
      left_join(a %>%
                  select(c(direction, 
                           time_window_id)),
                by="time_window_id") %>%  
      rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
      mutate(
        max_ht_wind_speed_interval = case_when(
          max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
          max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
          max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
          max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
          TRUE                      ~ "> 12 m/s"
        )
      ) %>% 
      select(-c(max_ht_ws)) %>% 
      filter(direction %in% input.bydirection_select) %>% 
      rename("alpha" = "ts_alpha_pl_capped", "Direction" = "direction") %>% 
      mutate(
        max_ht_wind_speed_interval = factor(
          max_ht_wind_speed_interval,
          levels = c("0 - 3 m/s", "3 - 6 m/s", "6 - 9 m/s", "9 - 12 m/s", "> 12 m/s")
        )
      ) -> df
    n <- length(unique(df$Direction))
    ncol0 <- function(x){
      print("ncol0")
      if(n > 9 & n <= 16)
      {4}
      else if(n > 4 & n <= 9){3}
      else {NULL}
    }
    nrow0 <- function(x){
      print("nrow0")
      if(n <= 4) {2}
      else if (n > 4 & n <= 9) {3}
      else {4}
    } 
    
    df %>%
      ggplot() +
      geom_histogram(aes(x = alpha,
                         fill = max_ht_wind_speed_interval),
                     bins = input.bin,
                     size = 1.5) +
      coord_cartesian(xlim = c(-1,1.5))+
      scale_x_continuous(expand = c(0,0)) +
      scale_y_continuous(expand = c(0,0)) +
      labs(title = system_name,
           subtitle = subtitle_name,
           x="Power Law Shear Alpha",y="Count",
           fill = "Wind Speed for Max \nSelected Height")+
      scale_fill_brewer(palette = "Dark2") +
      facet_wrap(~Direction, ncol = ncol0(), nrow = nrow0(), scales = 'free', labeller = label_both) +
      geom_vline(aes(xintercept = min(input.alpha),
                     color=lowlim),
                 alpha=0.8,
                 linetype = 2,
                 size=1.25,)+
      geom_vline(aes(xintercept = max(input.alpha),
                     color=highlim),
                 alpha=0.8,
                 linetype = 2,
                 size=1.25) +
      guides(color=guide_legend(override.aes=list(color = c("red", "blue"),
                                                  fill  = c("white", "white"),
                                                  linetype = c("dashed", "dashed")
      ),
      keyheight = 4
      )) +
      scale_color_manual(name = "Parameters", values =c("red","blue")) +
      theme_minimal() +
      theme(
        axis.title = element_text(size = 16,
                                  face = "bold"),
        legend.title = element_text(face = "bold", size= 12),
        legend.text = element_text(face = "bold", size = 10),
        plot.title = element_blank(),
        plot.subtitle = element_blank(),
        panel.background = element_rect(fill = "white",colour = "white"),
        plot.background = element_rect(fill = "white",colour = "white"),
        axis.text.x = element_text(face = "bold", size = 13),
        axis.text.y = element_text(face = "bold", size = 13),
        strip.text = element_text(size = 15, hjust = 0 , face = "bold"),
        axis.line.x = element_line(color="black", size = 0.3),
        axis.line.y = element_line(color="black", size = 0.3),
        panel.spacing = unit(2, "lines"))
  },error = function(e){
    print("create_grid_plot_selected_bydirection_max_ht failed")
    cat("ERROR :",conditionMessage(e), "\n")
    no_data_plot()
  })
  
}

add_col_for_direction <- function(winddata_mean_){
  print("add_col_for_direction")
  
  winddata_mean_ %>%
    select(contains(c("WD","wd"))) -> wind_col_data 
  
  if(ncol(wind_col_data) != 0){
    colnames(wind_col_data) %>%
      str_sort(numeric = TRUE, decreasing = TRUE) ->sorted_column_name 
    
    setcolorder(wind_col_data, c(sorted_column_name)) -> ordered_wd_df 
    max.col(!is.na(ordered_wd_df[1:length(sorted_column_name)]), "first") -> index 
    
    unlist(lapply(1:length(index), function(x) ordered_wd_df[x, index[x]])) -> wd  
    winddata_mean_ %>% select(c(date_time,all_of(contains("WS")))) -> final_result 
    cbind(final_result, wd) -> final_result 
  } else {
    winddata_mean_
  }
  
}

add_all_cols_for_direction <- function(winddata_mean_){
  print("add_all_cols_for_direction")
  winddata_mean_ %>% colnames()->oldnames
  winddata_mean_ %>% colnames() %>% str_replace_all("_u_fffd", "")->newnames
  winddata_mean_ %>% 
    data.table::setnames(oldnames, newnames) -> final_result
}

create_matrix_alpha_filtered <- function(alpha_z0_master,month_threshold,hour_threshold){
  tryCatch({
  print("create_matrix_alpha_filtered")
  alpha_z0_master %>% 
    filter(Month %in% c(month_threshold %>% as.character())) %>% 
    filter(Hour %in% c(hour_threshold %>% as.character())) %>% 
    select(c(Month,Hour,alpha_capped)) %>% 
    spread(Month,alpha_capped) %>% 
    mutate(Hour = hours[Hour]) -> a
  brks <- quantile(a %>% select(-Hour), probs = seq(0, 1, .05), na.rm = TRUE)
  clrs <- round(seq(245, 173, length.out = length(brks) + 1), 0) %>%
    
    {paste0("rgb(", ., ",", .,",245)")}
  datatable(a,
            class = 'cell-border stripe display nowrap',
            rownames = F,
            options = list(
              dom ="t",
              pageLength = 25, 
              lengthChange = FALSE,
              columnDefs = list(list(className = 'dt-left', targets = "_all")),
              columnDefs = list(list(width = '40px', targets = "_all")),
              autoWidth = FALSE)
  ) %>% 
    formatRound(columns=colnames(a %>% select(-Hour)),digits=4) %>% 
    
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                lineHeight = '80%',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                lineHeight = '80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                lineHeight = '80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
  },error = function(e){
    print("scatter_plot2_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
  })
}

create_matrix_alpha_capped_filtered <- function(alpha_z0_master,month_threshold,hour_threshold){
  tryCatch({
  print("create_matrix_alpha_capped_filtered")
  alpha_z0_master %>% 
    filter(Month %in% c(month_threshold%>% as.character())) %>% 
    filter(Hour %in% c(hour_threshold %>% as.character())) %>% 
    select(c(Month,Hour,alpha_capped)) %>% 
    spread(Month,alpha_capped) %>% 
    mutate(Hour = hours[Hour]) -> a 
  brks <- quantile(a %>% select(-Hour), probs = seq(0, 1, .05), na.rm = TRUE)
  clrs <- round(seq(245, 173, length.out = length(brks) + 1), 0) %>%
    {paste0("rgb(", ., ",", .,",245)")}
  datatable(a,
            class = 'cell-border stripe display nowrap',
            rownames = F,
            options = list(dom = "t",
                           pageLength = 25, 
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-left', targets = "_all")),
                           columnDefs = list(list(width = '40px', targets = "_all")),
                           autoWidth = FALSE)
  ) %>% 
    formatRound(columns=colnames(a %>% select(-Hour)),digits=4) %>% 
    
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                lineHeight = '80%',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                lineHeight = '80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                lineHeight = '80%',
                backgroundColor = styleInterval(brks, clrs),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')
  },error = function(e){
    print("scatter_plot2_func failed")
    cat("ERROR :",conditionMessage(e), "\n")
   })
}

create_matrix_z0_filtered <- function(alpha_z0_master,month_threshold,hour_threshold){
  print("create_matrix_z0_filtered")
  alpha_z0_master %>% 
    filter(Month %in% c(month_threshold %>% as.character())) %>% 
    filter(Hour %in% c(hour_threshold %>% as.character())) %>% 
    select(c(Month,Hour,z0)) %>% 
    spread(Month,z0) -> a
  datatable(a,
            filter = 'top',
            class = 'cell-border stripe',
            rownames = F,
            options = list(pageLength = 25, 
                           autoWidth = TRUE)
  ) %>% 
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'lightblue',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'pink',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
}

create_matrix_z0_capped_filtered <- function(alpha_z0_master,month_threshold,hour_threshold){
  print("create_matrix_z0_capped_filtered")
  alpha_z0_master %>% 
    filter(Month %in% c(month_threshold %>% as.character())) %>% 
    filter(Hour %in% c(hour_threshold %>% as.character())) %>% 
    select(c(Month,Hour,z0_capped)) %>% 
    spread(Month,z0_capped) -> a
  datatable(a,
            filter = 'top',
            class = 'cell-border stripe',
            rownames = F,
            options = list(pageLength = 25, 
                           autoWidth = TRUE)
  ) %>% 
    formatStyle(fontSize = "10pt", "Hour",
                fontWeight = 'bold',
                `text-align` = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Jan","Mar","May","Jul","Sep","Nov"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'lightblue',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left') %>% 
    formatStyle(fontSize = "10pt", c(intersect(colnames(a),c("Feb","Apr","Jun","Aug","Oct","Dec"))),
                `text-align` = 'left',
                fontWeight = 'bold',
                background = styleColorBar( c(0,20), 'pink',angle = -90),
                backgroundSize = '98% 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'left')  
}

create_proportion_graph_byhour <- function(ts_master,
                                           max_height_sensor_name_optimal_table){
  tryCatch({
  print("create_proportion_graph_byhour")
  ts_master %>% 
    dplyr::select(c(
      date_time,
      all_of(max_height_sensor_name_optimal_table))) %>% 
    mutate(hour = date_time %>% hour()) %>% 
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    mutate(max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor(levels = c("0 - 3 m/s", "3 - 6 m/s", "6 - 9 m/s", "9 - 12 m/s", "> 12 m/s")),
           hour = hour %>% factor()) %>% 
    select(c(hour,max_ht_wind_speed_interval)) %>% 
    group_by(hour,max_ht_wind_speed_interval) %>% 
    count()  %>% rename("observations" = "n") %>% 
    ggplot(aes(x = hour,
               y = observations,
               fill = max_ht_wind_speed_interval)) +
    geom_col()+
    theme_classic(base_size = 15)+ 
    theme(plot.title = element_text(size = 25,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text = element_text(size = 12, face = "bold"),
          legend.text = element_text(face = "bold", size = 10),
          legend.title = element_text(face = "bold", size = 12),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white")
    )
  },error = function(e){
    print("create_proportion_graph_byhour failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_proportion_graph_bydirection <- function(ts_master,max_height_sensor_name_optimal_table,system_name,subtitle_name){
  
  tryCatch({
  print("create_proportion_graph_bydirection")
    # Define all possible combinations of directions and value intervals
    directions <- c("N","NNE","NE","ENE","E","ESE","SE","SSE","S","SSW","SW","WSW","W","WNW","NW","NNW")
    value_intervals <- rev(c("<= -0.1","-0.1 - 0","0 - 0.1", "0.1 - 0.2", "0.2 - 0.3", "0.3 - 0.4", ">= 0.4"))
    
    # Create a data frame with all possible combinations
    all_combinations <- expand.grid(Direction = factor(directions, levels = directions),
                                    values_interval = factor(value_intervals, levels = value_intervals))
    
    # Now apply the rest of your transformation and aggregation
    result <- ts_master %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          is.na(WD) ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>% 
      rename("alpha_capped" = ts_alpha_pl_capped) %>%
      mutate(values_interval = case_when(
        alpha_capped <= -0.1 ~ "<= -0.1",
        alpha_capped > -0.1 & alpha_capped < 0 ~ "-0.1 - 0",
        alpha_capped >= 0 & alpha_capped < 0.1 ~ "0 - 0.1",
        alpha_capped >= 0.1 & alpha_capped < 0.2 ~ "0.1 - 0.2",
        alpha_capped >= 0.2 & alpha_capped < 0.3 ~ "0.2 - 0.3",
        alpha_capped >= 0.3 & alpha_capped < 0.4 ~ "0.3 - 0.4",
        alpha_capped >= 0.4 ~ ">= 0.4"
      )) %>% 
      mutate(values_interval = factor(values_interval, levels = rev(c("<= -0.1","-0.1 - 0","0 - 0.1", "0.1 - 0.2", "0.2 - 0.3", "0.3 - 0.4", ">= 0.4"))), 
             direction = factor(direction, levels = directions)) %>% 
      group_by(direction, values_interval) %>% 
      count() %>% 
      rename("Observations" = "n", "Direction" = "direction") %>% 
      mutate(Direction = factor(Direction, levels = directions)) 
    
    # Now left join with the full set of combinations
    final_result <- all_combinations %>%
      left_join(result, by = c("Direction", "values_interval")) %>%
      mutate(Observations = ifelse(is.na(Observations), 0, Observations))
  # ts_master %>% 
  #   dplyr::select(-c(date_time,
  #                    time_window_id)) %>% 
  #   rename("WD" = all_of(starts_with("WD"))) %>% 
  #   mutate(
  #     direction = case_when(
  #       WD >= 0 & WD < 11.25 ~ "N",
  #       WD >= 11.25 & WD < 33.75 ~ "NNE",
  #       WD >= 33.75 & WD < 56.25 ~ "NE",
  #       WD >= 56.25 & WD < 78.75 ~ "ENE",
  #       WD >= 78.75 & WD < 101.25 ~ "E",
  #       WD >= 101.25 & WD < 123.75 ~ "ESE",
  #       WD >= 123.75 & WD < 146.25 ~ "SE",
  #       WD >= 146.25 & WD < 168.75 ~ "SSE",
  #       WD >= 168.75 & WD < 191.25 ~ "S",
  #       WD >= 191.25 & WD < 213.75 ~ "SSW",
  #       WD >= 213.75 & WD < 236.25 ~ "SW",
  #       WD >= 236.25 & WD < 258.75 ~ "WSW",
  #       WD >= 258.75 & WD < 281.25 ~ "W",
  #       WD >= 281.25 & WD < 303.75 ~ "WNW",
  #       WD >= 303.75 & WD < 326.25 ~ "NW",
  #       WD >= 326.25 & WD < 348.75 ~ "NNW",
  #       WD >= 348.75 & WD <= 360 ~ "N",
  #       WD %>% is.na() ~ "NA",
  #       TRUE     ~ "NA"
  #     )
  #   ) %>% 
  #   rename("alpha_capped" = ts_alpha_pl_capped) %>%
  #   mutate(values_interval = case_when(
  #     alpha_capped <= -0.1 ~ "<= -0.1",
  #     alpha_capped > -0.1 & alpha_capped < 0 ~ "-0.1 - 0",
  #     alpha_capped >= 0 & alpha_capped < 0.1 ~ "0 - 0.1",
  #     alpha_capped >= 0.1 & alpha_capped < 0.2 ~ "0.1 - 0.2",
  #     alpha_capped >= 0.2 & alpha_capped < 0.3 ~ "0.2 - 0.3",
  #     alpha_capped >= 0.3 & alpha_capped < 0.4 ~ "0.3 - 0.4",
  #     alpha_capped >= 0.4 ~ ">= 0.4"
  #   )) %>% 
  #   mutate(values_interval = values_interval %>% factor(levels = rev(c("<= -0.1","-0.1 - 0","0 - 0.1", "0.1 - 0.2", "0.2 - 0.3", "0.3 - 0.4", ">= 0.4"))), 
  #          direction = direction %>% factor()) %>% 
  #   group_by(direction,values_interval) %>% 
  #   count()  %>% rename("Observations" = "n","Direction"="direction") %>% 
  #   mutate(Direction = Direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
  #                                                      "SE","SSE","S","SSW","SW","WSW",
  #                                                      "W","WNW","NW","NNW"))) %>% 
  #   filter(Direction!="NA", !is.na(values_interval)) -> data1
  
  
  final_result %>% 
    ungroup() %>% 
    dplyr::select(-values_interval) %>% 
    mutate(Direction = Direction %>% as.character()) %>% 
    group_by(Direction) %>% 
    summarise(sum = Observations %>% sum(na.rm = T)) -> data2
  
  pretty(c(0,data2$sum)) -> yaxisbreaks
  
  final_result %>% 
    ggplot(aes(x = Direction,
               y = Observations,
               fill = values_interval))  +
    geom_col(col = "black", size = 0.5)+
    labs(title = system_name,
         subtitle = subtitle_name,
         fill = "Power Law\nShear Alpha") +
    theme_classic(base_size = 15) + 
    theme(plot.title = element_blank(),
          plot.subtitle = element_blank(),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          strip.text = element_text(size = 28, face = "bold"),
          legend.text = element_text(face = "bold", size = 10),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          legend.title = element_text(face = "bold", size = 12)
    ) +
    scale_fill_manual(values = rev(colorRampPalette(get_color_palette())(7))) +
    scale_y_continuous(breaks = yaxisbreaks, limits = c(0, max(yaxisbreaks)))
  },error = function(e){
    print("create_proportion_graph_bydirection failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_matrix_alpha_filtered_report <- function(alpha_z0_master,month_threshold,hour_threshold){
  tryCatch({
  print("create_matrix_alpha_filtered_report")
  alpha_z0_master %>% 
    filter(Month %in% c(month_threshold %>% as.character())) %>% 
    filter(Hour %in% c(hour_threshold %>% as.character())) %>% 
    select(c(Month,Hour,alpha)) %>% 
    spread(Month,alpha) ->b
  
  
  b %>% 
    mutate(All=apply(b[,-1], 1, mean))->c
  
  c %>% 
    pivot_longer(-1) %>% 
    group_by(name) %>% 
    summarise(mean = value %>% mean(na.rm = T)) %>% 
    pivot_wider(names_from = name, values_from = mean) -> monthmean
  
  c %>% 
    full_join(monthmean) -> c
  
  c %>% 
    mutate(Hour = Hour %>% as.character()) -> c
  
  
  c[nrow(c)+1,1] <- "All Hours"
  
  c %>% 
    mutate_if(is.numeric, round, 4)
  },error = function(e){
    print("create_proportion_graph_bydirection failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
  })
}

create_ridge_plot_all_month <- function(ts_master,month_threshold,input.alpha, system_name, subtitle_name){
  tryCatch({
  print("create_ridge_plot_all_month")
  lowlim <- sprintf('Lower Limit (%.1f)',min(input.alpha))
  highlim <- sprintf('Upper Limit (%.1f)',max(input.alpha))
  
  ts_master %>%
    select(c(date_time,ts_alpha_pl_capped)) %>%
    mutate(Month = date_time %>%lubridate::month(label = TRUE)) %>%
    filter(Month %in% c(month_threshold %>% as.character())) %>%
    dplyr::select(-c(date_time)) %>%
    rename("alpha" = "ts_alpha_pl_capped") %>%
    gather("method", "value", 1:1)  %>%
    mutate(Month = Month %>% fct_rev()) %>%
    ggplot( aes(x = value, y = Month, fill = stat(density)*50*2 ))+
    stat_density_ridges(geom = "density_ridges_gradient", calc_ecdf = F,
                        scale=0.95,show.legend = NA,from=-1,to=1.3) +
    scale_fill_viridis_c( name= "Density Count", direction = -1)+
    geom_vline(aes(xintercept = min(input.alpha),
                   color=lowlim),
               alpha=0.8,
               linetype = 2,
               size=1.25,)+
    geom_vline(aes(xintercept = max(input.alpha),
                   color=highlim),
               alpha=0.8,
               linetype = 2,
               size=1.25) +
    
    guides(color=guide_legend(override.aes=list(color = c("red", "blue"),
                                                fill  = c("white", "white"),
                                                linetype = c("dashed", "dashed")
    ),
    keyheight = 4
    )) +
    scale_color_manual(name = "Parameters", values =c("red","blue")) +
    
    
    theme_classic(base_size = 5) +
    labs(title = system_name,
         subtitle = subtitle_name,
         y="", x ="Power Law Shear Alpha",aes(fill='Count'))+
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      axis.text.y = element_text(size = 13, face = "bold"),
      axis.text.x = element_text(size = 13, face = "bold"),
      axis.title.x = element_text(size = 15, face = "bold"),
      legend.text = element_text(face = "bold", size = 11),
      legend.title = element_text(face = "bold", size = 14),
      panel.background = element_rect(fill = "white",colour = "white"),
      plot.background = element_rect(fill = "white",colour = "white"),
      strip.text.x = element_text(size = 17, face = "bold"),
      panel.grid.major.x = element_line("gray",linetype = 1,size=0.3))+
    scale_x_continuous(breaks = seq(min(input.alpha),max(input.alpha), by = 0.2),
                       limits = c(min(input.alpha),max(input.alpha)),
                       labels= seq(min(input.alpha),max(input.alpha), by = 0.2)) -> ridge_plot_all_month
  ggplot_build(ridge_plot_all_month) -> ggp
  ggp$layout$panel_params[[1]]$x.sec$scale$breaks -> xlabs
  na.omit(xlabs) -> xlabs
  if(!max(input.alpha) %in% xlabs) {
    xlabs[length(xlabs) + 1] <- max(input.alpha)
  }
  
  ridge_plot_all_month +
    scale_x_continuous(
      breaks = xlabs,
      labels = xlabs
    ) -> ridge_plot_all_month
  
  ridge_plot_all_month
  },error = function(e){
    print("create_ridge_plot_all_month failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
  
}

filt_palette = c("#4954F9", "#8E94FF", "#CABBFF" ,"#BA9FE7", "#9E74D0") 

create_value_box_alpha_z0_bymonth_filtered <- function(bymonth_master, month_threshold){
  
  print("create_value_box_alpha_z0_bymonth_filtered")
  bymonth_master %>% 
    filter(month %in% c(month_threshold %>% as.character()))->df1
  
  
  df1 %>% 
    select(month,bymonth_alpha_pl,
           bymonth_z0_ll_capped) %>% 
    mutate_if(is.numeric,round,9) %>%  
    rename("Alpha" = bymonth_alpha_pl,
           "Month" = month,
           "z0" = bymonth_z0_ll_capped)-> data_tab
  #rounding alpha values to 6 decimals
  data_tab <- data_tab %>%
    mutate(Alpha = round(Alpha, 6))
  data_tab_master = data_tab
  t(data_tab_master) -> data_tab_transpose
  data.frame(data_tab_transpose) -> data_tab_transpose1
  colnames(data_tab_transpose1) = data_tab$Month
  data_tab_transpose1[!rownames(data_tab_transpose1) %in% c("Month"),] -> data_tab_transpose2
  data_tab_transpose2 <- as.data.frame(data_tab_transpose2) 
  colnames(data_tab_transpose2) <-  data_tab$Month
  row.names(data_tab_transpose2) <- NULL
  rowname_column <- c("Alpha", "z0")
  data_tab_transpose2 = cbind(" " = rowname_column, data_tab_transpose2)
  clrs = (colorRampPalette(colors = filt_palette)(length(month_threshold))) 
  colours = data_tab %>% transmute(Alpha = clrs[rank(Alpha, ties.method = "min")],
                                   z0 = clrs[rank(z0,ties.method = "min")])  %>% t() %>% as.data.frame() 
  
  colnames(colours) = colnames(data_tab_transpose1)
  print(colours)
  print(data_tab_transpose2)
  data_tab_transpose2 -> az_bymonth
  # ts part 
  bymonth_master %>% 
    filter(month %in% c(month_threshold %>% as.character()))->df1
  
  df1 %>% 
    select(month,ts) %>% 
    mutate_if(is.numeric,round,6) %>%  
    rename(
      "Month" = month,
      "Timestamp" = ts)-> data_tab
  
  data_tab %>% 
    mutate(total_timestamp=data_tab$Timestamp %>% sum()) %>% 
    mutate(Percentage_Timestamp=round((Timestamp / total_timestamp) * 100, 2)) %>%
    select(-c(total_timestamp))->data_tab
  
  data_tab_master = data_tab
  t(data_tab_master) -> data_tab_transpose
  data.frame(data_tab_transpose) -> data_tab_transpose1
  colnames(data_tab_transpose1) = data_tab$Month
  data_tab_transpose1[!rownames(data_tab_transpose1) %in% c("Month"),] -> data_tab_transpose2
  data_tab_transpose2 <- as.data.frame(data_tab_transpose2) 
  colnames(data_tab_transpose2) <-  data_tab$Month
  row.names(data_tab_transpose2) <- NULL
  rowname_column <- c("Number of timestamps","Frequency (%)")
  data_tab_transpose2 = cbind(" " = rowname_column, data_tab_transpose2)
  data_tab_transpose2 -> ts_bymonth
  az_bymonth %>% rbind(ts_bymonth) -> data_tab_transpose2
  data_tab_transpose2 <- data_tab_transpose2 %>%
    mutate(across(everything(), as.character))
  data_tab_transpose2_formatted <- data_tab_transpose2 %>%
    mutate(
      across(2:(length(month_threshold)+1), ~ {
        value_in_row2 <- .[2]
        numeric_value <- as.numeric(value_in_row2)
        
        output_column <- as.character(.)
        
        # We only format if the value is actually a number
        if (!is.na(numeric_value)) {
          
          # --- LOGIC HAS BEEN UPDATED ---
          
          # 1. IF the number is small (and not zero), use scientific format.
          if (abs(numeric_value) < 0.001 && numeric_value != 0) {
            output_column[2] <- formatC(numeric_value, format = "e", digits = 2)
            
            # 2. ELSE, for all other numbers, format with a fixed number of decimals.
          } else {
            # This formats numbers like 5.6 to "5.60" and 0 to "0.00"
            output_column[2] <- formatC(numeric_value, format = "f", digits = 6)
          }
        }
        
        # Return the fully formatted column
        output_column
      })
    )
  # data table
  datatable(data_tab_transpose2_formatted, 
            class = 'cell-border',
            rownames = FALSE,
            options = list(dom = "t",
                           scrollX = TRUE,
                           pageLength = nrow(data_tab_transpose2_formatted),
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-center', 
                                                  targets = 1:1)))) %>%
    formatStyle(fontSize = "8pt", colnames(data_tab_transpose2),
                fontFamily= "Verdana",
                `text-align` = 'center') %>% 
    formatStyle(columns = colnames(data_tab_transpose2)[1], fontWeight = 'bold',fontFamily= "Verdana") %>% 
    formatStyle(columns = colnames(data_tab_transpose2)[1:length(colnames(data_tab_transpose2))],fontFamily= "Verdana") -> p
  
  data_tab_transpose2_formatted %>% head(2) -> conditional_table
  for (i in names(conditional_table)[2:ncol(conditional_table)]) { 
    levels = (conditional_table[i] %>% pull()) 
    values = c(as.character((colours[i]) %>%  pull())) 
    p = p %>% formatStyle(columns = i, backgroundColor = styleEqual(levels,values))
  }
  
  p
  
}

create_value_box_alpha_z0_bydirection_filtered <- function(bydirection_master, direction_threshold,ht){
  print("create_value_box_alpha_z0_bydirection_filtered")
  
  all_dir <- tibble(direction = c("N","NNE","NE","ENE","E","ESE",
                                  "SE","SSE","S","SSW","SW","WSW",
                                  "W","WNW","NW","NNW"))
  
  
  bydirection_master %>%
    
    filter(direction %in% c(direction_threshold %>% as.character())) %>%
    select(direction,bydirection_alpha_pl,
           bydirection_z0_ll_capped) %>%
    full_join(all_dir) %>% 
    mutate(direction= direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                      "SE","SSE","S","SSW","SW","WSW",
                                                      "W","WNW","NW","NNW"))) %>%
    arrange(direction) %>%
    mutate_if(is.numeric,round,9) %>% 
    rename("Alpha" = bydirection_alpha_pl,
           "Direction" = direction,
           "z0" = bydirection_z0_ll_capped) ->table
  #rounding to 6 decimals
  table <- table %>%
    mutate(Alpha = round(Alpha, 6))
  t_table <- as.data.frame(t(table))
  colnames(t_table) <- table$Direction
  t_table <- t_table %>% tail(n = 2)
  clrs = (colorRampPalette(colors = filt_palette)(length(direction_threshold))) 
  colours = table %>% transmute(Alpha = clrs[rank(Alpha, ties.method = "min")],
                                z0 = clrs[rank(z0,ties.method = "min")])  %>% t() %>% as.data.frame() 
  colnames(colours) = colnames(t_table)
  rowname_column <- c("Alpha", "z0")
  
  t_table2_az = cbind(" " = rowname_column,t_table)

  bydirection_master %>%
    filter(direction %in% c(direction_threshold %>% as.character())) %>%
    select(direction,ts) %>%
    full_join(all_dir) %>% 
    mutate(direction= direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                      "SE","SSE","S","SSW","SW","WSW",
                                                      "W","WNW","NW","NNW"))) %>%
    arrange(direction) %>%
    mutate_if(is.numeric,round,6) %>% 
    rename(
      "Direction" = direction,
      "Timestamp" = ts) ->table
  table %>% 
    mutate(total_timestamp=table$Timestamp %>% sum(na.rm = TRUE)) %>% 
    mutate(Percentage_Timestamp=round((Timestamp / total_timestamp) * 100, 2)) %>%
    select(-c(total_timestamp))->table
  
  t_table <- as.data.frame(t(table))
  colnames(t_table) <- table$Direction
  row.names(t_table) <- NULL
  #t_table <- t_table %>% tail(n = 1)
  rowname_column <- c(" ","Number of timestamps","Frequency (%)")
  
  t_table2_ts = cbind(" " = rowname_column,t_table)
  t_table2_az %>% rbind(t_table2_ts) -> t_table2
  t_table2<-t_table2[-3,]
  t_table2 <- t_table2 %>%
    mutate(across(everything(), ~ as.character(.))) %>%
    replace(is.na(.), 0)
  t_table2_formatted <- t_table2 %>%
    mutate(
      across(1:17, ~ {
        value_in_row2 <- .[2]
        numeric_value <- as.numeric(value_in_row2)
        
        output_column <- as.character(.)
        
        # We only format if the value is actually a number
        if (!is.na(numeric_value)) {
          
          # --- LOGIC HAS BEEN UPDATED ---
          
          # 1. IF the number is small (and not zero), use scientific format.
          if (abs(numeric_value) < 0.001 && numeric_value != 0) {
            output_column[2] <- formatC(numeric_value, format = "e", digits = 2)
            
            # 2. ELSE, for all other numbers, format with a fixed number of decimals.
          } else {
            # This formats numbers like 5.6 to "5.60" and 0 to "0.00"
            output_column[2] <- formatC(numeric_value, format = "f", digits = 6)
          }
        }
        
        # Return the fully formatted column
        output_column
      })
    )
  if (length(direction_threshold)>1) {
    t_table2_formatted %>%
      datatable(
        class = 'cell-border',
        rownames = F,
        options = list(dom = "t",
                       ordering=F,
                       pageLength = nrow(t_table2_formatted),
                       lengthChange = FALSE,
                       scrollX = T,
                       columnDefs = list(list(className = 'dt-center',
                                              targets = 0:2)))) %>%
      formatStyle(fontSize = "8pt", colnames(t_table2),
                  fontFamily="Verdana",
                  `text-align` = 'center') %>% 
      formatStyle(columns = colnames(t_table2)[1], fontWeight = 'bold',fontFamily="Verdana") %>% 
      formatStyle(columns = colnames(t_table2)[2:length(colnames(t_table2))],fontFamily="Verdana")-> p
  }else{
    t_table2_formatted %>%
      datatable(
        class = 'cell-border',
        rownames = F,
        options = list(dom = "t",
                       ordering=F,
                       pageLength = nrow(t_table2_formatted),
                       lengthChange = FALSE,
                       scrollX = T,
                       columnDefs = list(list(className = 'dt-center',
                                              targets = 0:1)))) %>%
      formatStyle(fontSize = "8pt", colnames(t_table2),
                  fontFamily="Verdana",
                  `text-align` = 'center') %>% 
      formatStyle(columns = colnames(t_table2)[1], fontWeight = 'bold',fontFamily="Verdana") %>% 
      formatStyle(columns = colnames(t_table2)[2:length(colnames(t_table2))],fontFamily="Verdana")-> p
  }
  
  t_table2_formatted %>% head(2) -> temp_table
  for (i in names(temp_table)[2:(16+1)]) { 
    levels = temp_table[i] %>% pull() %>% as.character() 
    values = c(as.character((colours[i]) %>%  pull())) 
    p = p %>% formatStyle(columns = i, backgroundColor = styleEqual(levels,values))
    
  }
  if(ht != 0){
    p
  }
  
  
} 


create_value_box_alpha_z0_byhour_filtered <- function(byhour_master, hour_threshold,ht){

  print("create_value_box_alpha_z0_byhour_filtered")
  all_hours <- tibble(hour = seq(0, 23))
  byhour_master %>% 
    filter(hour %in% c(hour_threshold %>% as.character())) %>% 
    select(hour,byhour_alpha_pl,
           byhour_z0_ll_capped) %>% 
    full_join(all_hours) %>%
    mutate_if(is.numeric,round,9) %>%  
    rename("Alpha" = byhour_alpha_pl,
           "Hour" = hour,
           "z0" = byhour_z0_ll_capped) ->table
  
  table <- table %>%
    mutate(Alpha = round(Alpha, 6))
  table[order(table$Hour),] -> table
  t_table <- as.data.frame(t(table))
  colnames(t_table) <- table$Hour
  t_table1 <- t_table[!rownames(t_table) %in% c("Hour"),]
  t_table1 <- as.data.frame(t_table1) 
  colnames(t_table1) <-  table$Hour
  row.names(t_table1) <- NULL
  clrs = (colorRampPalette(colors = filt_palette)(ncol(t_table))) 
  colours = table %>% transmute(Alpha = clrs[rank(Alpha, ties.method = "min")],
                                z0 = clrs[rank(z0,ties.method = "min")])  %>% t() %>% as.data.frame() 
  
  rowname_column <- c("Alpha", "z0")
  t_table1 = cbind(" " = rowname_column,t_table1)
  colnames(colours) = colnames(t_table)
  print(t_table1)
  t_table1 -> az_byhour
  
  # ts part
  byhour_master %>% 
    filter(hour %in% c(hour_threshold %>% as.character())) %>% 
    select(hour,ts) %>% 
    full_join(all_hours) %>%
    mutate_if(is.numeric,round,6) %>%  
    rename(
      "Hour" = hour,
      "Timestamp" = ts) ->table
  table %>%
    mutate(total_timestamp = table$Timestamp %>% sum()) %>%
    mutate(Percentage_Timestamp = round((Timestamp / total_timestamp) * 100, 2))%>%
    select(-c(total_timestamp))->table

  table[order(table$Hour),] -> table
  t_table1 <- as.data.frame(t(table))
  colnames(t_table1) <- table$Hour
  t_table2 <- t_table1[!rownames(t_table1) %in% c("Hour"),]
  
  t_table2 <- as.data.frame(t_table2) 
  colnames(t_table2) <-  table$Hour
  row.names(t_table2) <- NULL
  rowname_column <- c("Number of timestamps","Frequency (%)")
  t_table2 = cbind(" " = rowname_column,t_table2)
  t_table2 -> ts_byhour
  az_byhour %>% rbind(ts_byhour) -> t_table2
  
  t_table2 <- t_table2 %>%
    mutate(across(everything(), ~ as.character(.))) %>%
    replace(is.na(.), 0)
  t_table2_formatted <- t_table2 %>%
    mutate(
      across(2:(length(hour_threshold)+1), ~ {
        value_in_row2 <- .[2]
        numeric_value <- as.numeric(value_in_row2)
        
        output_column <- as.character(.)
        
        # We only format if the value is actually a number
        if (!is.na(numeric_value)) {
          
          # --- LOGIC HAS BEEN UPDATED ---
          
          # 1. IF the number is small (and not zero), use scientific format.
          if (abs(numeric_value) < 0.001 && numeric_value != 0) {
            output_column[2] <- formatC(numeric_value, format = "e", digits = 2)
            
            # 2. ELSE, for all other numbers, format with a fixed number of decimals.
          } else {
            # This formats numbers like 5.6 to "5.60" and 0 to "0.00"
            output_column[2] <- formatC(numeric_value, format = "f", digits = 6)
          }
        }
        
        # Return the fully formatted column
        output_column
      })
    )
  
  t_table2_formatted %>%
    datatable(
      class = 'cell-border',
      rownames = F,
      options = list(dom = "t",
                     ordering=F,
                     pageLength = 20,
                     lengthChange = FALSE,
                     scrollX = T,
                     columnDefs = list(list(className = 'dt-center',
                                            targets = 0:2)))) %>%
    # formatRound(c(2:length(colnames(t_table2))), 4)%>%
    formatStyle(fontSize = "8pt", colnames(t_table2), 
                fontFamily="Verdana",
                `text-align` = 'center') %>% 
    formatStyle(columns = colnames(t_table2)[1], fontWeight = 'bold',fontFamily="Verdana") %>% 
    formatStyle(columns = colnames(t_table2)[2:length(colnames(t_table2))],fontFamily="Verdana")-> p
  
  t_table2_formatted %>% head(2) -> temp_table
  for (i in names(temp_table)[2:(ncol(temp_table))]) { 
    levels = c(temp_table[i] %>% pull() %>% as.character())
    values = c(as.character((colours[i]) %>%  pull())) 
    p = p %>% formatStyle(columns = i, backgroundColor = styleEqual(levels,values))
    
  }
  
  if(ht != 0) {
    p
  }
  
  
} 

create_bymonth_alpha_bar_graph <- function(bymonth_master,
                                           max_height_sensor_name_optimal_table,month_threshold,system_name,subtitle_name){

  tryCatch({
  print("create_bymonth_alpha_bar_graph")
  bymonth_master %>% 
    filter(month %in% c(month_threshold %>% as.character())) %>% 
    dplyr::select(c(
      month,
      bymonth_alpha_pl,
      all_of(max_height_sensor_name_optimal_table)
    )) %>%
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>%
    rename("alpha" = bymonth_alpha_pl) %>%
    mutate(max_ht_wind_speed_interval = max_ht_wind_speed_interval %>% factor()) %>% 
    mutate_if(is.numeric, round, 4) %>% arrange("month") -> df 
  
  df %>% 
    filter((alpha <= 0.4) & (alpha >= -0.1)) -> df1
  df1 %>% 
    filter((alpha >= 0)) -> df1_pos
  df1 %>% 
    filter((alpha < 0 )) -> df1_neg
  df %>% 
    filter(alpha > 0.4) -> df2
  
  
  df %>% 
    filter(alpha < -0.1) -> df3
  
  if (nrow(df1) == 0) {
    df1 <- rbind(df1,tibble(month = factor(as.character(df$month[1]),levels = month.abb), alpha = as.numeric(NA)))
  }
  if (nrow(df1_pos) == 0) {
    df1_pos <- rbind(df1_pos,tibble(month = factor(as.character(df$month[1]),levels = month.abb), alpha = as.numeric(NA)))
  }
  
  if (nrow(df1_neg) == 0) {
    df1_neg <- rbind(df1_neg,tibble(month = factor(as.character(df$month[1]),levels = month.abb), alpha = as.numeric(NA)))
  }
  
  if (nrow(df2) == 0) {
    df2 <- rbind(df2,tibble(month = factor(as.character(df$month[1]),levels = month.abb), alpha = as.numeric(NA)))
  }
  
  
  if (nrow(df3) == 0) {
    df3 <- rbind(df3,tibble(month = factor(as.character(df$month[1]),levels = month.abb), alpha = as.numeric(NA)))
  }
  
  
  df %>% 
    select('alpha') %>% na.trim() %>% 
    min()  -> min_bar_values
  
  mindecimal <- decimalnumcount(as.character(min_bar_values))
  accuracymin <- 5 * (10 ** (- mindecimal)) 
  
  round_any(min_bar_values, accuracy = accuracymin,f = floor) -> min_bar_values
  
  df %>% 
    select('alpha') %>% na.trim() %>% 
    max()  -> max_bar_values
  maxdecimal <- decimalnumcount(as.character(max_bar_values))
  accuracymax <- 5 * (10 ** (- maxdecimal)) 
  round_any(max_bar_values, accuracy = accuracymax,f = ceiling) -> max_bar_values
  breaks <- round(abs(max_bar_values - min_bar_values)/5,max(mindecimal,maxdecimal))
  
  if(breaks == 0){
    breaks <- round(abs(max_bar_values)/5,maxdecimal)
  }
  
  generate_alpha_break(min_bar_values,max_bar_values)[[2]] -> lab
  
  breaks_list <- generate_alpha_break_new(min_bar_values,max_bar_values)
  if(min_bar_values>0){
    0->y_min_lim
  }else{
    min_bar_values-breaks ->y_min_lim
  }

  df %>%
    ggplot(aes(x = month,
               y = alpha,
               fill = alpha
    )) +
    geom_col(data = df1,stat="identity", color = "black", width = (nrow(df)/12 - (nrow(df)/6)*breaks), 
             position = position_dodge2(width =(nrow(df)/12 - (nrow(df)/6)*breaks),
                                        preserve = "single"))+
    geom_col(data = df2, fill = "white", stat="identity", color = "black", width = (nrow(df)/12 - (nrow(df)/6)*breaks), 
             position = position_dodge2(width =(nrow(df)/12 - (nrow(df)/6)*breaks),
                                        preserve = "single"))+
    geom_col(data = df3, fill = "#800080",  stat="identity", color = "black", width = (nrow(df)/12 - (nrow(df)/6)*breaks), 
             position = position_dodge2(width =(nrow(df)/12 - (nrow(df)/6)*breaks),
                                        preserve = "single"))+
    coord_cartesian(ylim = c(min_bar_values-breaks,max_bar_values+breaks))+
    # scale_y_continuous(breaks = seq(min_bar_values-breaks,max_bar_values+breaks,breaks))+
    # scale_y_continuous(expand = c(0,0), breaks = generate_alpha_break(min_bar_values,max_bar_values)[[2]])+
    # scale_y_continuous(breaks = scales::pretty_breaks(10))+
    scale_y_continuous(expand=c(0,0),
                       limits=c(y_min_lim, max_bar_values + breaks),
                       breaks = generate_alpha_break(min_bar_values,max_bar_values)[[2]])+
    scale_x_discrete(limits = df$month) +
    scale_fill_gradientn(colours = get_color_palette(),
                         breaks=c(-0.1,0,0.1,0.2,0.3,0.4),
                         labels=c('<= -0.1',0,0.1,0.2,0.3,'>= 0.4'),
                         guide = guide_colorbar(frame.colour = "black",
                                                frame.linewidth = 2,
                                                ticks.colour = "black",
                                                barheight = 8,
                                                ticks.linewidth = 2),
                         limits=c(-0.1,0.4)) +
    geom_text(data = df1_pos,aes(label =  format(round(alpha,4),nsmall = 4), y = alpha), 
              size = 5,nudge_x = 0,
              nudge_y = breaks/6)+
    geom_text(data = df1_neg,aes(label =  format(round(alpha,4),nsmall = 4), y = alpha), 
              size = 5, nudge_x = 0,
              nudge_y = -breaks/6)+
    geom_text(data = df2,aes(label =  format(round(alpha,4),nsmall = 4), y = alpha), 
              size = 5, nudge_x = 0,
              nudge_y = breaks/10)+
    geom_text(data = df3,aes(label =  format(round(alpha,4),nsmall = 4), y = alpha), 
              size = 5, nudge_x = 0,
              nudge_y = -breaks/10)+
    
    labs(title = system_name,
         subtitle = subtitle_name,
         y = "Power Law Shear Alpha", 
         x = " ",size = 5,
         fill= "Power Law\nShear Alpha\n"
         
         
    ) +
    theme_classic(base_size = 8)+
    theme(panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          legend.text =  element_text(face = "bold", size = 12),
          legend.title = element_text(face = "bold", size = 14),
          panel.grid.major.y = element_line(colour = "gray",size = 0.3),
          panel.grid.minor.y = element_line(colour = "gray",size = 0.3),
          plot.subtitle = element_blank(),
          plot.title = element_blank(),  # Center title and move it up
          ) 
  },error = function(e){
    print("create_bymonth_alpha_bar_graph failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_proportion_graph_byhour_coloring <- function(ts_master,
                                                    max_height_sensor_name_optimal_table,hour_threshold){
  tryCatch({
  print("create_proportion_graph_byhour_coloring")
  diurnal_master %>% 
    filter(law %>% as.character() == "alpha_capped") %>% 
    dplyr::select(c(
      date_time,
      all_of(max_height_sensor_name_optimal_table))) %>% 
    mutate(hour = date_time %>% hour()) %>% 
    filter(hour %in% c(hour_threshold %>% as.character())) %>%  
    rename("max_ht_ws" = all_of(max_height_sensor_name_optimal_table)) %>%
    mutate(
      max_ht_wind_speed_interval = case_when(
        max_ht_ws > 0 & max_ht_ws < 3 ~ "0 - 3 m/s",
        max_ht_ws >= 3 & max_ht_ws < 6 ~ "3 - 6 m/s",
        max_ht_ws >= 6 & max_ht_ws < 9 ~ "6 - 9 m/s",
        max_ht_ws >= 9 & max_ht_ws < 12 ~ "9 - 12 m/s",
        TRUE                      ~ "> 12 m/s"
      )
    ) %>% 
    rename("alpha_capped" = ts_alpha_pl) %>%
    mutate(alpha_capped_interval = case_when(
      alpha_capped > 0 & alpha_capped < 0.5 ~ "0 - 0.5 m/s",
      alpha_capped >= 0.5 & alpha_capped < 0.7 ~ "0.5 - 0.7 m/s",
      alpha_capped >= 0.7 & alpha_capped < 0.9 ~ "0.7 - 0.9 m/s",
      alpha_capped >= 0.9 & alpha_capped < 1 ~ "0.9 - 1 m/s",
      TRUE                      ~ "> 1 m/s"
      
    )) %>% 
    
    mutate(alpha_capped_interval = alpha_capped_interval %>% factor(levels = c("0 - 0.5 m/s", "0.5 - 0.7 m/s", "0.7 - 0.9 m/s", "0.9 - 1 m/s", "> 1 m/s")),
           hour = hour %>% factor()) %>% 
    select(c(hour,alpha_capped_interval)) %>% 
    group_by(hour,alpha_capped_interval) %>% 
    count()  %>% rename("observations" = "n") %>% 
    ggplot(aes(x = hour,
               y = observations,
               fill = alpha_capped_interval)) +
    geom_col()+
    theme(plot.title = element_text(size = 25,
                                    hjust=0.5, face = "bold"),
          axis.title = element_text(size = 18, face = "bold"),
          axis.text = element_text(size = 18, face = "bold"),
          strip.text = element_text(size = 28, face = "bold"),
          legend.text = element_text(face = "bold", size = 14),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          legend.title = element_blank())
  },error = function(e){
    print("create_proportion_graph_byhour_coloring failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}
create_variation_alpha_byhour <- function(ts_master,hour_threshold,system_name,subtitle_name){
  tryCatch({
  print("create_variation_alpha_byhour")
  ts_master %>%
    dplyr::select(c(
      ts_alpha_pl,
      date_time)) %>% 
    drop_na() %>% 
    mutate(hour = date_time %>% hour()) %>% 
    filter(hour %in% c(hour_threshold %>% as.character())) %>% 
    rename("alpha_capped" = ts_alpha_pl) %>%
    mutate(values_interval = case_when(
      alpha_capped <= -0.1 ~ "<= -0.1",
      alpha_capped > -0.1 & alpha_capped < 0 ~ "-0.1 - 0",
      alpha_capped >= 0 & alpha_capped < 0.1 ~ "0 - 0.1",
      alpha_capped >= 0.1 & alpha_capped < 0.2 ~ "0.1 - 0.2",
      alpha_capped>= 0.2 & alpha_capped < 0.3 ~ "0.2 - 0.3",
      alpha_capped >= 0.3 & alpha_capped < 0.4 ~ "0.3 - 0.4",
      alpha_capped >= 0.3 ~ ">= 0.4"
      
    )) %>% 
    mutate(values_interval = values_interval %>% factor(levels = rev(c("<= -0.1","-0.1 - 0","0 - 0.1", "0.1 - 0.2", "0.2 - 0.3", "0.3 - 0.4", ">= 0.4"))), 
           hour = hour %>% factor()) %>% 
    select(c(hour,values_interval)) %>% 
    group_by(hour,values_interval) %>%
    count()  %>% rename("Observations" = "n","Hour"="hour") %>% 
    drop_na()  -> data1
  
  data1 %>% 
    group_by(Hour) %>% 
    summarise(sum = sum(Observations, na.rm = T)) -> data2
  
  pretty(c(0,data2$sum)) -> yaxisbreaks
  
  if(length(unique(data1$Hour))!=24){
    all_hours <- tibble(Hour = factor(0:23, levels = 0:23))
    data1 <- all_hours %>%
      left_join(data1, by = "Hour") %>%
      mutate(Observations = replace_na(Observations,0))
  }
  
  data1 %>% 
    ggplot(aes(x = Hour,
               y = Observations,
               fill = values_interval
    )) +
    labs(
      title = system_name,
      subtitle = subtitle_name,
      fill = paste("Power Law","Shear Profile",sep = "\n"))+
    geom_col(col = "black", size = 0.5)+
    theme_classic(base_size = 15)+ 
    theme(plot.title = element_blank(),
          plot.subtitle = element_blank(),
          axis.title = element_text(size = 16, face = "bold"),
          axis.text = element_text(size = 13, face = "bold"),
          legend.text = element_text(face = "bold", size = 10),
          panel.background = element_rect(fill = "white",colour = "white"),
          plot.background = element_rect(fill = "white",colour = "white"),
          legend.title = element_text(face = "bold", size = 12)) +
    scale_fill_manual(values = rev(colorRampPalette(get_color_palette())(7))) +
    scale_y_continuous(breaks = yaxisbreaks,limits = c(0,max(yaxisbreaks)))
  },error = function(e){
    print("create_variation_alpha_byhour failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
}

create_windrose_graph<- function(bydirection_master, direction_threshold,system_name, subtitle_name){
  tryCatch({
  print("create_windrose_graph")
  c(c("N","NNE","NE","ENE","E","ESE",
      "SE","SSE","S","SSW","SW","WSW",
      "W","WNW","NW","NNW")) %>%
    factor(levels = c("N","NNE","NE","ENE","E","ESE",
                      "SE","SSE","S","SSW","SW","WSW",
                      "W","WNW","NW","NNW")) %>%
    enframe(value = "direction") %>%
    mutate(alpha_capped = 0) %>%
    dplyr::select(-1) -> dir_df
  
  n <- 16
  bydirection_master %>%
    filter(direction %in% c(direction_threshold %>% as.character()))%>%
    filter(direction!="NA") %>%
    mutate(s = direction) %>%
    dplyr::select(c(bydirection_alpha_pl,direction)) %>%
    rename("alpha_capped" = bydirection_alpha_pl) %>%
    mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                       "SE","SSE","S","SSW","SW","WSW",
                                                       "W","WNW","NW","NNW"))) %>%
    bind_rows(dir_df) -> data_for_windrose
  
  
  
  max(data_for_windrose$alpha_capped, na.rm = T)%>% round(2) -> permax
  min(data_for_windrose$alpha_capped, na.rm = T) %>% round(2) -> permin
  
  if(permax <= 0.5){
    mbrper <- 0.05
  }else if(permax <= 1){
    mbrper <- 0.1
  } else if(permax <= 1.3){
    mbrper <- 0.2
  }
  tibble(direction = data_for_windrose$direction %>% unique(),
         alpha_capped = seq(permin, ((permax + 0.1)), mbrper) %>% last()) -> vlinedata
  
  tibble(direction = data_for_windrose$direction %>% unique(),
         alpha_capped = seq(permin, ((permax + 0.1)), mbrper) %>% first()) -> vlinedata_neg
  
  data_for_windrose %>%
    arrange(direction) %>%
    slice(1) %>%
    pull(direction) -> annotate_var
  
  data_for_windrose %>% 
    filter(alpha_capped <= 0.4 , alpha_capped >= -0.1) -> data_for_windrose1
  
  data_for_windrose %>% 
    filter(alpha_capped > 0.4) -> data_for_windrose2
  
  if(nrow(data_for_windrose2) == 0){
    tibble(direction = "N" %>% factor(),
           alpha_capped = NA %>% as.numeric()) -> data_for_windrose2
  }
  
  data_for_windrose %>% 
    filter(alpha_capped <  -0.1) -> data_for_windrose3
  
  if(nrow(data_for_windrose3) == 0){
    tibble(direction = "N" %>% factor(),
           alpha_capped = NA %>% as.numeric()) -> data_for_windrose3
  }
  
  compass_levels <- c("N","NNE","NE","ENE","E","ESE",
                      "SE","SSE","S","SSW","SW","WSW",
                      "W","WNW","NW","NNW")
  
  data_for_windrose1 %>%
    ggplot(aes(x = direction,
               y = alpha_capped ,
               fill = alpha_capped,
               tooltip = alpha_capped %>% round(3) %>% paste0("%"),
               data_id = alpha_capped)) +
    geom_col(data = vlinedata,
             aes(x = direction,
                 y = alpha_capped),
             width = 0.01,
             color = "grey90",
             fill = "grey90") +
    geom_col(data = vlinedata_neg,
             aes(x = direction,
                 y = alpha_capped),
             width = 0.01,
             color = "grey90",
             fill = "grey90") +
    geom_hline(yintercept = seq(permin, ((permax + 0.1)), mbrper),
               size = 0.3, alpha = 0.7, color = "grey") +
    geom_bar(stat="identity",colour="black") +
    geom_bar_interactive(stat="identity",colour="black") +
    geom_col(data = data_for_windrose2, 
             aes(x = direction, y = alpha_capped), fill = "white", color = "black") +
    geom_col(data = data_for_windrose3, 
             aes(x = direction, y = alpha_capped), fill = "#79306f", color = "black") +
    coord_polar(start = -(360/(2*n))*pi/180) +
    annotate("text",
             x = annotate_var,
             y = seq(permin, ((permax + 0.1)), mbrper),
             label = paste0(seq(permin, ((permax + 0.1)), mbrper) %>% round(3)),
             color = "black",
             size = 4) +
    scale_y_continuous(breaks = seq(0,100,10)) +
    scale_fill_gradientn(colours = get_color_palette(),
                         breaks=c(-0.1,0,0.1,0.2,0.3,0.4),
                         labels=c('<= -0.1',0,0.1,0.2,0.3,'>= 0.4'),
                         guide = guide_colorbar(frame.colour = "black",
                                                frame.linewidth = 2,
                                                ticks.colour = "black",
                                                barheight = 8,
                                                ticks.linewidth = 2),
                         limits=c(-0.1,0.4))+ 
    labs(x = '',
         y = '',
         title = system_name,
         subtitle = subtitle_name,
         fill = "Power Law\nShear Alpha\n") +
    theme(plot.title = element_blank(),
          plot.subtitle = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.text.y = element_blank(),
          axis.ticks = element_blank(),
          axis.text.x = element_text(face = "bold", size = 13),
          legend.position = "right",
          panel.background = element_rect(fill = "white",
                                          size = 1),
          panel.grid.major = element_line(color = "#696363", size = 0.3),
          legend.text = element_text(size = 10,colour = "black"),
          legend.title = element_text(face = "bold", size = 12)) +
    scale_x_discrete(
      limits = compass_levels,
      labels = paste0(seq(0, 360, by = 360/n), "\u00b0")
    )
  },error = function(e){
    print("create_windrose_graph failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

custom_replace_na_function <- function(wind_speeds, input.windspeed_threshold){
  print("custom_replace_na_function")
  ifelse((wind_speeds < input.windspeed_threshold), NA, wind_speeds)
}

is_mast_present_in_long_cleaned_filename <- function(mast,long_cleaned_filename){
  print("is_mast_present_in_long_cleaned_filename")
  rx_find(value = mast) %>% grepl(long_cleaned_filename)
}

create_power_law_exponent_vs_hour <-function(byhour_winddata_mean_az,by_month_hour_winddata_mean_az,system_name,subtitle_name){
  tryCatch({
  print("create_power_law_exponent_vs_hour")
  byhour_winddata_mean_az %>%
    select(hour,byhour_alpha_pl) %>% 
    mutate(month= "All Data")%>% 
    rename(by_month_hour_alpha_pl = byhour_alpha_pl) -> all_data 
  
  
  by_month_hour_winddata_mean_az  %>% 
    select(hour,month,by_month_hour_alpha_pl) %>% rbind(all_data) ->new_df
  new_df$month <- factor(new_df$month, levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec", "All Data"),
                         labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec", "All Data"))
  colourCount = length(unique(new_df$month))
  mycolors <- colorRampPalette(brewer.pal(9, "Set1"))(colourCount-1)
  mycolors <- append(mycolors,"#000000") 
  
  max(new_df$by_month_hour_alpha_pl, na.rm = T) -> yaend
  min(new_df$by_month_hour_alpha_pl, na.rm = T) -> yastart
  pretty(c(yastart,yaend)) -> yaxisbreaks
  
  ggplot() + geom_line(data = new_df,
                       aes(y=by_month_hour_alpha_pl,
                           x=hour,col=month),size=2) +scale_color_manual(values = mycolors)+
    labs(title = system_name,
         subtitle = subtitle_name,
         y="Power Law Shear Alpha",x="Hour",color="Month")+ 
    theme_bw() + theme(legend.position = "right",
                       axis.text.x = element_text(face = "bold",
                                                  size = 13),
                       axis.text.y = element_text(face = "bold",
                                                  size = 13),
                       legend.title = element_text(face = "bold",
                                                   colour = "#000000", 
                                                   size = 15),
                       axis.title = element_text(face = "bold", size = 15),
                       legend.text = element_text(face = "bold", size = 9),
                       panel.background = element_rect(fill = "white",
                                                       color = "black",
                                                       size = 1),
                       panel.grid.major = element_line("gray",linetype = 1),
                       panel.grid.minor = element_line("gray"),
                       plot.title = element_blank(),
                       plot.subtitle = element_blank(),
                       legend.key.size = unit(1, "cm"),
                       legend.key.width = unit(1, "cm"),
                       legend.key.height = unit(0.8, "cm"))+
    scale_x_continuous(breaks = seq(0,23,by=1),labels = seq(0,23,by=1)) +
    scale_y_continuous(breaks = yaxisbreaks, limits = c(min(yaxisbreaks),max(yaxisbreaks)))
  },error = function(e){
    print("create_power_law_exponent_vs_hour failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

shinyInput = function(FUN, len, id, ...) {
  print("shinyInput")
  inputs = character(len)
  for (i in seq_len(len)) {
    inputs[i] = as.character(FUN(paste0(id, i), label = NULL, ...))
  }
  inputs
}

create_table_direction_vs_power_law_exponent <- function(bydirection_master){
  print("create_table_direction_vs_power_law_exponent")
  bydirection_master %>% 
    select(c(direction,bydirection_alpha_pl_capped))%>% 
    mutate("Power law exponent" = bydirection_alpha_pl_capped %>% round(3)) %>% 
    mutate(direction= direction %>% factor(levels = c("N","NA","NNE","NE","ENE","E","ESE",
                                                      "SE","SSE","S","SSW","SW","WSW",
                                                      "W","WNW","NW","NNW"))) %>%arrange(direction)%>%
    rename("Direction"=direction) %>%
    select(-bydirection_alpha_pl_capped) %>%
    filter(Direction!= "NA") ->b
  
  brks <- quantile(b[2], probs =  seq(0, 1, .05), na.rm = TRUE)
  clrs <- round(seq(255, 40, length.out = length(brks) + 1), 0) %>%
    {paste0("rgb(", ., ",", ., ",255)")}
  
  b -> ksncknknk
  
}


decimalplaces <- function(x) {
  if ((x %% 1) != 0) {
    nchar(strsplit(sub('0+$', '', as.character(x)), ".", fixed=TRUE)[[1]][[2]])
  } else {
    return(0)
  }
}


power_scale_min <- function(x,l) {
  if(l == 0){
    return (x - 0.5)
  }
  
  modnum = 5*(10**(-l))
  
  y = x %% modnum
  if((x - y) == x){
    return (x - modnum)
  }
  else{
    return (x - y)
  }
}



power_scale_max <- function(x,l) {
  
  if(l == 0){
    return (x + 1)
  }
  
  modnum = 10*(10**(-l))
  
  y = x %% modnum
  if((x - y) == x){
    return (x + modnum)
  }
  else{
    return (x + (modnum-y))
  }
}
create_wind_comparision_graph_power<- function(master_tab,input.summary_ht){
  tryCatch({
  master_tab %>% 
    filter(`Height[m]` == input.summary_ht) -> master_tab
  
  master_tab %>% 
    select(`Windspeed [m/s]`) %>% 
    min() %>% round(4)  -> min_bar_height
  mindecimal <- decimalnumcount(as.character(min_bar_height))
  accuracymin <- 5 * (10 ** (- mindecimal)) 
  round_any(min_bar_height, accuracymin, floor) -> min_bar_values
  
  master_tab  %>% 
    select(`Windspeed [m/s]`) %>% 
    max() %>% round(4)  -> max_bar_height
  
  maxdecimal <- decimalnumcount(as.character(max_bar_height))
  accuracymax <- 5 * (10 ** (- maxdecimal)) 
  round_any(max_bar_height, accuracymax, floor) -> max_bar_values
  
  abs(max_bar_values - min_bar_values) -> difval
  
  tibble(ref = c(3,2,1,0.5,0.25,0.1,0.2,0.01,0.02,0.04,0.001),
         ybreak = c(0.5, 0.2, 0.1, 0.05, 0.025, 0.01,0.02, 0.001, 0.002,0.004,0.0001),
         value = difval) %>% 
    mutate(diff = abs(ref - value)) %>% 
    arrange(diff) %>% 
    slice(1) %>% 
    pull(ybreak) -> breaks 
  
  
  round(min_bar_values, 3)  -> seqa
  (max_bar_values + (breaks*2)) %>% round(3) -> seqb
  
  if(difval == 0){
    breaks <- 0.01
    min_bar_values - breaks -> seqa
    max_bar_values + breaks -> seqb
  }
  
  # seq(seqa, seqb, 0.025) %>% length()
  law.labs <- c("Comparison of Power Law Methods","Comparison of Log Law Methods")
  variable_names <- list(
    "Power" = "Comparison of Power Law Methods",
    "Log" = "Comparison of Log Law Methods"
  )
  
  variable_labeller <- function(variable,value){
    return(variable_names[value])
  }
  
  master_tab$Method %>% factor(c("Constant","Month","Hour","Direction","Month Hour","Timestamp"),ordered = T)->master_tab$Method
  master_tab$Law %>% factor(c("Power","Log"),ordered = T) -> master_tab$Law
  
  master_tab %>%
    filter(master_tab$`Height[m]` == input.summary_ht) %>% 
    #filter(!(Method %in% "Timestamp")) %>%
    filter(Law == "Power") %>%
    ggplot() +
    aes(x = Method,y = `Windspeed [m/s]`) +
    geom_col(position = "identity",
             colour="black",
             width = 0.75,
             aes(fill = factor(Law))
             , show.legend = FALSE
    )+
    scale_fill_manual(values = c("#ec761d","#008799"))+
    facet_wrap(vars(Law), ncol = 2L, nrow = 1L,scales = "free",
               labeller = (variable_labeller)
    ) +
    annotate("text", x = Inf, y = Inf, label = "", vjust=1, hjust=1)+
    labs(title = "",
         subtitle =  "",
         x="",y="Mean Windspeed [m/s]") +
    theme_classic(base_size = 12) +
    theme(strip.text = element_text(size = 15,face = "bold"),
          strip.background = element_blank(),
          plot.title = element_blank(),
          plot.subtitle = element_blank(),
          legend.position = "right",
          axis.text.x = element_text(face = "bold",
                                     size = 13 , angle = 45,hjust = 1),
          axis.text.y = element_text(face = "bold",
                                     size = 13),
          legend.title = element_text(face = "bold",
                                      colour = "#000000", 
                                      size = 13),
          axis.text = element_text(face = "bold", size = 13),
          axis.title = element_text(face = "bold", size = 16),
          legend.text = element_text(face = "bold", size = 9),
          panel.border = element_rect(colour = "black", fill = NA),
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "gray", size = 0.3),
          panel.grid.minor = element_line(color = "gray", size = 0.3),
          legend.key.size = unit(1, "cm"),
          legend.key.width = unit(1, "cm"),
          legend.key.height = unit(0.8, "cm"))+
    scale_y_continuous(
      breaks = seq(0, 26, breaks),
      labels = function(x) format(x,digits = 3,nsmall = 3)
    )+
    coord_cartesian(ylim = c(seqa,seqb))+
    geom_text(aes(label = format(round(`Windspeed [m/s]`,3),nsmall = 3) ),hjust = 0.5, vjust = -0.5,
              direction = "x", size = 4,position = position_dodge(width = 1),show.legend=FALSE)-> plot
  
  
  ggplot_build(plot)-> ggp
  
  
  ggp$layout$panel_params[[1]]$y.sec$breaks -> ylabss
  
  na.omit(ylabss) -> ylabss1
  
  ylabss1 %>% as.numeric() -> ylabels_ploted
  
  if(length(ylabels_ploted) > 13 & length(ylabels_ploted) < 26){
    ylabels_ploted %>% 
      enframe() %>% 
      slice(seq(1,100,2)) %>% 
      pull(value) -> new_y_breaks
    
    plot +
      scale_y_continuous(
        breaks = new_y_breaks,
        labels = function(x) format(x,digits = 3,nsmall = 3)
      ) -> final_comparison_plot
    
  } else if(length(ylabels_ploted) > 26){
    ylabels_ploted %>% 
      enframe() %>% 
      slice(seq(1,100,4)) %>% 
      pull(value) -> new_y_breaks
    plot +
      scale_y_continuous(
        breaks = new_y_breaks,
        labels = function(x) format(x,digits = 3,nsmall = 3)
      ) -> final_comparison_plot
    
  } else {
    plot -> final_comparison_plot
  }
  
  
  final_comparison_plot
  },error = function(e){
    print("create_wind_comparision_graph_power failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_wind_comparision_graph_log<- function(master_tab,input.summary_ht){
  
  tryCatch({
  print("create_wind_comparision_graph_log")
  
  
  master_tab %>% 
    filter(`Height[m]` == input.summary_ht) %>% 
    filter(!(Method %in% "Timestamp")) -> master_tab
  
  master_tab %>% 
    select(`Windspeed [m/s]`) %>% 
    min() %>% round(4)  -> min_bar_height
  mindecimal <- decimalnumcount(as.character(min_bar_height))
  accuracymin <- 5 * (10 ** (- mindecimal)) 
  round_any(min_bar_height, accuracymin, floor) -> min_bar_values
  
  master_tab  %>% 
    select(`Windspeed [m/s]`) %>% 
    max() %>% round(4)  -> max_bar_height
  
  maxdecimal <- decimalnumcount(as.character(max_bar_height))
  accuracymax <- 5 * (10 ** (- maxdecimal)) 
  round_any(max_bar_height, accuracymax, floor) -> max_bar_values
  
  abs(max_bar_values - min_bar_values) -> difval
  
  tibble(ref = c(3,2,1,0.5,0.25,0.1,0.2,0.01,0.02,0.04,0.001),
         ybreak = c(0.5, 0.2, 0.1, 0.05, 0.025, 0.01,0.02, 0.001, 0.002,0.004,0.0001),
         value = difval) %>% 
    mutate(diff = abs(ref - value)) %>% 
    arrange(diff) %>% 
    slice(1) %>% 
    pull(ybreak) -> breaks 
  
  
  round(min_bar_values, 3)  -> seqa
  (max_bar_values + (breaks*2)) %>% round(3) -> seqb
  
  if(difval == 0){
    breaks <- 0.01
    min_bar_values - breaks -> seqa
    max_bar_values + breaks -> seqb
  }
  
  # seq(seqa, seqb, 0.025) %>% length()
  law.labs <- c("Comparison of Power Law Methods","Comparison of Log Law Methods")
  variable_names <- list(
    "Power" = "Comparison of Power Law Methods",
    "Log" = "Comparison of Log Law Methods"
  )
  
  variable_labeller <- function(variable,value){
    return(variable_names[value])
  }
  
  master_tab$Method %>% factor(c("Constant","Month","Hour","Direction","Month Hour","Timestamp"),ordered = T)->master_tab$Method
  master_tab$Law %>% factor(c("Power","Log"),ordered = T) -> master_tab$Law
  
  master_tab %>%
    filter(master_tab$`Height[m]` == input.summary_ht) %>% 
    filter(!(Method %in% "Timestamp")) %>%
    filter(Law == "Log") %>%
    ggplot() +
    aes(x = Method, y = `Windspeed [m/s]`) +
    geom_col(position = "identity",
             colour="black",
             width = 0.75,
             aes(fill = factor(Law))
             , show.legend = FALSE
    )+
    scale_fill_manual(values = c("#008799"))+
    facet_wrap(vars(Law), ncol = 2L, nrow = 1L,scales = "free",
               labeller = (variable_labeller)
    ) +
    annotate("text", x = Inf, y = Inf, label = "", vjust=1, hjust=1)+
    labs(title = "",
         subtitle = "",
         x="",y="Mean Windspeed [m/s]") +
    theme_classic(base_size = 12) +
    theme(strip.text = element_text(size = 15,face = "bold"),
          strip.background = element_blank(),
          plot.title = element_blank(),
          plot.subtitle = element_blank(),
          legend.position = "right",
          axis.text.x = element_text(face = "bold",
                                     size = 13 , angle = 45,hjust = 1),
          axis.text.y = element_text(face = "bold",
                                     size = 13),
          legend.title = element_text(face = "bold",
                                      colour = "#000000", 
                                      size = 13),
          axis.text = element_text(face = "bold", size = 13),
          axis.title = element_text(face = "bold", size = 16),
          legend.text = element_text(face = "bold", size = 9),
          panel.border = element_rect(colour = "black", fill = NA),
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "gray", size = 0.3),
          panel.grid.minor = element_line(color = "gray", size = 0.3),
          legend.key.size = unit(1, "cm"),
          legend.key.width = unit(1, "cm"),
          legend.key.height = unit(0.8, "cm"))+
    scale_y_continuous(
      breaks = seq(0, 26, breaks),
      labels = function(x) format(x,digits = 3,nsmall = 3)
    )+
    coord_cartesian(ylim = c(seqa,seqb))+
    geom_text(aes(label = format(round(`Windspeed [m/s]`,3),nsmall = 3) ),hjust = 0.5, vjust = -0.5,
              direction = "x", size = 4,position = position_dodge(width = 1),show.legend=FALSE) -> plot
  
  
  ggplot_build(plot)-> ggp
  
  
  ggp$layout$panel_params[[1]]$y.sec$breaks -> ylabss
  
  na.omit(ylabss) -> ylabss1
  
  ylabss1 %>% as.numeric() -> ylabels_ploted
  
  if(length(ylabels_ploted) > 13 & length(ylabels_ploted) < 26){
    ylabels_ploted %>% 
      enframe() %>% 
      slice(seq(1,100,2)) %>% 
      pull(value) -> new_y_breaks
    
    plot +
      scale_y_continuous(
        breaks = new_y_breaks,
        labels = function(x) format(x,digits = 3,nsmall = 3)
      ) -> final_comparison_plot
    
  } else if(length(ylabels_ploted) > 26){
    ylabels_ploted %>% 
      enframe() %>% 
      slice(seq(1,100,4)) %>% 
      pull(value) -> new_y_breaks
    plot +
      scale_y_continuous(
        breaks = new_y_breaks,
        labels = function(x) format(x,digits = 3,nsmall = 3)
      ) -> final_comparison_plot
    
  } else {
    plot -> final_comparison_plot
  }
  
  
  final_comparison_plot
  },error = function(e){
    print("create_wind_comparision_graph_log failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
}


create_wind_comparision_graph<- function(allheights_means,input.summary_ht,system_name,subtitle_name){
    
  tryCatch({
  print("create_wind_comparision_graph")
  
  allheights_means %>% 
      mutate(`Windspeed [m/s]` = `Windspeed [m/s]` %>% round(3),
             MoMM = MoMM %>% round(3)) -> allheights_means
    
    
  allheights_means %>% 
    filter(`Height[m]` == input.summary_ht) -> allheights_means
  
  allheights_means %>% 
    select(MoMM) %>% 
    min(na.rm=T) %>% round(3)  -> min_bar_height
  # mindecimal <- decimalnumcount(as.character(min_bar_height))
  # accuracymin <- 5 * (10 ** (- mindecimal)) 
  # round_any(min_bar_height, accuracymin, floor) -> min_bar_values
  
  allheights_means  %>% 
    select(MoMM) %>% 
    max(na.rm=T) %>% round(3)  -> max_bar_height
  
  # maxdecimal <- decimalnumcount(as.character(max_bar_height))
  # accuracymax <- 5 * (10 ** (- maxdecimal)) 
  # round_any(max_bar_height, accuracymax, floor) -> max_bar_values
  # 
  max_bar_height -> max_bar_values
  min_bar_height -> min_bar_values
  
  abs(max_bar_values - min_bar_values) -> difval
  
  tibble(ref = c(3,2,1,0.5,0.25,0.1,0.05,0.02,0.01,0.005,0.001),
         ybreak = c(0.5, 0.2, 0.1, 0.05, 0.025, 0.02,0.01, 0.005, 0.002,0.001,0.001),
         value = difval) %>% 
    mutate(diff = abs(ref - value)) %>% 
    arrange(diff) %>% 
    slice(1) %>% 
    pull(ybreak) -> breaks 
  
  if(breaks == 0.01){
    ylabdec <- 2
  } else {
    ylabdec <- 3
  }
  
  # if (breaks==0.01){
  #   breaks<-0.001
  # }else if(breaks>.02){
  #   breaks<-.002
  # }else{
  #   breaks<-.002
  # }
  
  if(max_bar_values == min_bar_values){
    breaks <- abs(max_bar_values)/2
  } else {
    breaks <- abs(max_bar_values - min_bar_values)/4
  }

 
  
  if(difval < 0.01){
    round_any(min_bar_height, 0.005+0.001,floor)  -> seqa 
    round_any(max_bar_values, 0.005+0.001,ceiling)  -> seqb 
    
  }else if (difval < 0.015){
    round_any(min_bar_height, 0.006+0.002,floor)  -> seqa 
    round_any(max_bar_values, 0.006+0.002,ceiling)  -> seqb 
  } else{
    round(min_bar_values, 3)  -> seqa
    round(max_bar_values+0.050, 3)  -> seqb
  }
  
  # round(min_bar_values, 4)  -> seqa
  # (max_bar_values + (breaks*2)) %>% round(4) -> seqb
  # 
  # if(difval == 0){
  #   breaks <- 0.01
  #   min_bar_values - breaks -> seqa
  #   max_bar_values + breaks -> seqb
  # }
  
  
  # seq(seqa, seqb, 0.025) %>% length()
  law.labs <- c("Comparison of Power Law Methods","Comparison of Log Law Methods")
  variable_names <- list(
    "Power" = paste0("Comparison of Power Law Methods at ",input.summary_ht,"m"),
    "Log" = paste0("Comparison of Log Law Methods at ",input.summary_ht,"m")
  )
  
  variable_labeller <- function(variable,value){
    return(variable_names[value])
  }
  # Capitalize Law and factor all columns BEFORE filtering
  allheights_means <- allheights_means %>%
    mutate(
      Law = str_to_title(Law),
      Combination = factor(Combination, levels = unique(Combination)),
      Method = factor(Method, levels = c("Constant", "Month", "Hour", "Direction", "Month Hour", "Timestamp"), ordered = TRUE),
      Law = factor(Law, levels = c("Power", "Log"))
    )
  
  # NOW filter for plotting
  plot_data <- allheights_means %>%
    filter(`Height[m]` == input.summary_ht)
  
  # ---------- LEGEND LABEL FIX (DO NOT MOVE) ----------
  combos <- as.character(unique(plot_data$Combination))
  
  base_palette <- c("#ffc7c6","#f9b400","#9dba00",
                    "#46b9b9","#6680cf","#6b479c")
  
  colors <- rep(base_palette, length.out = length(combos))
  names(colors) <- combos
  
  wrap86 <- function(x) {
    if (nchar(x) <= 86) return(x)
    paste0(substr(x, 1, 86), "\n", substr(x, 87, nchar(x)))
  }
  
  # Ensure minimum visible range
  if (abs(seqb - seqa) < 0.05) {
    mid <- mean(c(seqa, seqb))
    seqa <- mid - 0.05
    seqb <- mid + 0.05
  }
  range_val <- seqb - seqa
  
  lower_pad <- max(0.05, range_val * 0.15)
  upper_pad <- max(0.08, range_val * 0.20)
  
  seqa <- seqa - lower_pad
  seqb <- seqb + upper_pad
  
  legend_labels <- vapply(combos, wrap86, character(1))
  names(legend_labels) <- combos
  # ---------------------------------------------------
    ggplot(data = plot_data) +
    aes(fill = Combination, y = MoMM,x = Method ) +
    geom_col(position="dodge", 
             colour="black"
    )+
    scale_fill_manual(
      values = colors,
      labels = legend_labels
    )+    facet_wrap(vars(Law), ncol = 2L, nrow = 1L,scales = "free",
               labeller = (variable_labeller)
    )+
    annotate("text", x = Inf, y = Inf, label = "", vjust=1, hjust=1)+
    labs(title = system_name,
         subtitle = subtitle_name,
         x="",y="MoMM Windspeed [m/s]") +
    theme_classic(base_size = 12) +
    theme(strip.text = element_text(size = 15,face = "bold"),
          strip.background = element_blank(),
          plot.title = element_blank(),
          plot.subtitle = element_blank(),
          legend.position = "bottom",
          legend.box = "vertical",
          axis.text.x = element_text(face = "bold",
                                     size = 13 , angle = 45,hjust = 1),
          axis.text.y = element_text(face = "bold",
                                     size = 13),
          legend.title = element_text(face = "bold",
                                      colour = "#000000", 
                                      size = 13),
          axis.text = element_text(face = "bold", size = 13),
          axis.title = element_text(face = "bold", size = 16),
          legend.text = element_text(face = "bold", size = 9),
          panel.border = element_rect(colour = "black", fill = NA),
          panel.background = element_rect(fill = "white",
                                          color = "black",
                                          size = 1),
          panel.grid.major = element_line(color = "gray", size = 0.3),
          panel.grid.minor = element_line(color = "gray", size = 0.3),
          legend.key.size = unit(1, "cm"),
          legend.key.width = unit(1, "cm"),
          legend.key.height = unit(0.8, "cm"),
          plot.margin = margin(t = 10, r = 10, b = 60, l = 10))+
    scale_y_continuous(
      breaks = scales::pretty_breaks(n = 6),
      labels = function(x) format(x, digits = ylabdec, nsmall = ylabdec),
      expand = expansion(mult = c(0, 0.05))
    )+
    coord_cartesian(ylim = c(seqa,seqb))+
    geom_text(aes(label = format(round(`MoMM`,3),nsmall = 3) ),hjust = -0.2, vjust = 0.5,angle =90,
              direction = "x", size = 4,position = position_dodge(width = 1),show.legend=FALSE)+
    guides(fill = guide_legend(ncol  = 1, byrow = TRUE))-> plot
  
  plot -> final_comparison_plot
  # ggplot_build(plot)-> ggp
  # 
  # 
  # ggp$layout$panel_params[[1]]$y.sec$breaks -> ylabss
  # 
  # na.omit(ylabss) -> ylabss1
  # 
  # ylabss1 %>% as.numeric() -> ylabels_ploted
  # 
  # if(length(ylabels_ploted) > 13 & length(ylabels_ploted) < 26){
  #   ylabels_ploted %>% 
  #     enframe() %>% 
  #     slice(seq(1,100,2)) %>% 
  #     pull(value) -> new_y_breaks
  #   
  #   plot +
  #     scale_y_continuous(
  #       breaks = new_y_breaks,
  #       labels = function(x) format(x,digits = ylabdec,nsmall = ylabdec)
  #     ) -> final_comparison_plot
  #   
  # } else if(length(ylabels_ploted) > 26 & length(ylabels_ploted) < 100){
  #   ylabels_ploted %>% 
  #     enframe() %>% 
  #     slice(seq(1,100,4)) %>% 
  #     pull(value) -> new_y_breaks
  #   plot +
  #     scale_y_continuous(
  #       breaks = new_y_breaks,
  #       labels = function(x) format(x,digits = ylabdec,nsmall = ylabdec)
  #     ) -> final_comparison_plot
  #   
  # }else if(length(ylabels_ploted) >= 100){
  #   ylabels_ploted %>% length()->len_y_labels
  #   # seq(1,len_y_labels,10)
  #   ylabels_ploted %>% 
  #     enframe() %>% 
  #     slice(seq(0,len_y_labels,10)) %>% 
  #     pull(value) -> new_y_breaks
  #   plot +
  #     scale_y_continuous(
  #       breaks = new_y_breaks,
  #       labels = function(x) format(x,digits = ylabdec,nsmall = ylabdec)
  #     ) -> final_comparison_plot
    
    
  # } else {
  #   plot -> final_comparison_plot
  # }
  # 
  
  final_comparison_plot
  },error = function(e){
    print("create_wind_comparision_graph failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
  
  #Reference (Do Not Delete)
  # tibble(ref = c(3,2,1,0.5,0.25,0.1,0.2,0.01,0.02,0.04,0.001),
  #        ybreak = c(0.5, 0.2, 0.1, 0.05, 0.025, 0.01,0.02, 0.001, 0.002,0.004,0.0001)) %>% 
  #   ggplot(aes(ref, ybreak)) +
  #   geom_point() +
  #   scale_y_continuous(breaks = seq(0,1,0.05)) +
  #   scale_x_continuous(breaks = seq(0,4,0.1))
  
  
}

color_pallete <- function(no_of_colors){
  print("color_pallete")
  mycolors <- colorRampPalette(brewer.pal(9, "Set1"))(no_of_colors)
}

create_summary_ts_alpha <- function(df){
  print("create_summary_ts_alpha")
  df %>% 
    select(starts_with("ws_pl"),
           starts_with("ws_ll"),
           "ts_alpha_pl_capped") %>%
    summarise_all(mean, na.rm = TRUE) %>% 
    round(2) -> ts_summary_table
  
  method <- "Timestamp"
  ts_summary_table %>% select("ts_alpha_pl_capped") -> ts_alpha_summary
  ts_summary_table %>% 
    select(starts_with("ws_ll")) %>% 
    t() -> ts_ll_summary
  ts_summary_table %>% 
    select(starts_with("ws_pl")) %>%
    t() -> ts_pl_summary
  cbind(ts_pl_summary,ts_ll_summary,ts_alpha_summary,method) -> summary_ts
  colnames(summary_ts) <- c("Power","Log","Alpha","Method")
  summary_ts
}

create_summary_const_alpha <- function(df){
  print("create_summary_const_alpha")
  df %>% 
    select(starts_with("ws_pl"),
           starts_with("ws_ll"),
           "constant_alpha_pl_capped")  %>%
    round(2)-> const_summary_table
  
  method <- "Constant"
  const_summary_table %>% select("constant_alpha_pl_capped") -> const_alpha_summary
  const_summary_table %>% select(starts_with("ws_ll")) %>% 
    t() -> const_ll_summary
  const_summary_table %>%
    select(starts_with("ws_pl")) %>%  
    t() -> const_pl_summary
  cbind(const_pl_summary,const_ll_summary,const_alpha_summary,method) -> summary_const
  colnames(summary_const) <- c("Power","Log","Alpha","Method")
  summary_const
}

create_summary_month_alpha <- function(df){
  print("create_summary_month_alpha")
  df %>%  
    select(starts_with("ws_pl"),
           starts_with("ws_ll"),
           "bymonth_alpha_pl_capped") %>%
    summarise_all(mean, na.rm = TRUE)%>%
    round(2) -> bymonth_summary_table
  
  bymonth_summary_table%>% select("bymonth_alpha_pl_capped")->bymonth_alpha_summary
  method <- "Month"
  bymonth_summary_table %>% 
    select(starts_with("ws_ll")) %>%  
    t() -> bymonth_ll_summary
  bymonth_summary_table %>% 
    select(starts_with("ws_pl")) %>%  
    t() -> bymonth_pl_summary 
  cbind(bymonth_pl_summary,bymonth_ll_summary,bymonth_alpha_summary,method) -> summary_month
  colnames(summary_month) <- c("Power","Log","Alpha","Method")
  summary_month
}

create_summary_hour_alpha <- function(df){
  print("create_summary_hour_alpha")
  df %>%  
    select(starts_with("ws_pl"),
           starts_with("ws_ll"),
           "byhour_alpha_pl_capped") %>% 
    summarise_all(mean, na.rm = TRUE)%>%
    round(2) -> byhour_summary_table
  
  method <- "Hour"
  byhour_summary_table %>% select(byhour_alpha_pl_capped)-> byhour_alpha_summary
  byhour_summary_table %>% 
    select(starts_with("ws_ll")) %>% 
    t() -> byhour_ll_summary
  byhour_summary_table %>% 
    select(starts_with("ws_pl")) %>% 
    t() -> byhour_pl_summary
  cbind(byhour_pl_summary,byhour_ll_summary,byhour_alpha_summary,method) -> summary_byhour
  colnames(summary_byhour) <- c("Power","Log","Alpha","Method")
  summary_byhour
}

create_summary_month_hour_alpha <- function(df){
  print("create_summary_month_hour_alpha")
  df %>%  
    select(starts_with("ws_pl"),
           starts_with("ws_ll"),
           "by_month_hour_alpha_pl_capped") %>% 
    summarise_all(mean, na.rm = TRUE) %>% 
    round(2)-> by_month_hour_summary_table
  
  method <- "Month And Hour"
  by_month_hour_summary_table %>% 
    select(by_month_hour_alpha_pl_capped)-> bymonth_hour_alpha_summary
  by_month_hour_summary_table %>% 
    select(starts_with("ws_ll")) %>% t -> bymonth_hour_ll_summary
  
  by_month_hour_summary_table %>% select(starts_with("ws_pl")) %>% 
    t()-> bymonth_hour_pl_summary
  cbind(bymonth_hour_pl_summary,bymonth_hour_ll_summary,
        bymonth_hour_alpha_summary,method) -> summary_by_month_hour
  colnames(summary_by_month_hour) <- c("Power","Log","Alpha","Method")
  summary_by_month_hour
  
}

create_summary_direction_alpha <- function(df){
  print("create_summary_direction_alpha")
  df %>%  
    select(starts_with("ws_pl"),
           starts_with("ws_ll"),matches("bydirection_alpha_pl_capped") )%>% 
    summarise_all(mean, na.rm = TRUE) %>%
    round(2) -> bydirection_summary_table
  
  method<-"Direction"
  bydirection_summary_table %>% 
    select(bydirection_alpha_pl_capped)->bydirection_alpha_summary
  bydirection_summary_table %>% 
    select(starts_with("ws_ll")) %>% 
    t() -> bydirection_ll_summary
  bydirection_summary_table %>% 
    select(starts_with("ws_pl")) %>% 
    t() -> bydirection_pl_summary
  cbind(bydirection_pl_summary,bydirection_ll_summary,
        bydirection_alpha_summary,method) -> sm_bydirection
  colnames(sm_bydirection) <- c("Power","Log","Alpha","Method")
  sm_bydirection
}


create_master_final_wind_estimate_direction <- function(df1,df2,df3,df4,df5,df6){
  print("create_master_final_wind_estimate_direction")
  summary_ts <- create_summary_ts_alpha(df1)
  summary_const <- create_summary_const_alpha(df2)
  summary_month <- create_summary_month_alpha(df3)
  summary_hour <- create_summary_hour_alpha(df4)
  summary_month_hour <- create_summary_month_hour_alpha(df5)
  summary_bydirection <- create_summary_direction_alpha(df6)
  
  rbind(summary_ts,summary_const,summary_month,
        summary_hour,summary_month_hour,summary_bydirection) %>% 
    rownames_to_column(var = "Height") %>% 
    mutate(Height = Height %>% parse_number()) %>% 
    pivot_longer(-c(Height,Alpha,Method),
                 names_to="Law",values_to="Windspeed") -> summary_tab
  
  summary_tab
  
}

create_master_final_wind_estimate <- function(df1,df2,df3,df4,df5){
  print("create_master_final_wind_estimate")
  summary_ts <- create_summary_ts_alpha(df1)
  summary_const <- create_summary_const_alpha(df2)
  summary_month <- create_summary_month_alpha(df3)
  summary_hour <- create_summary_hour_alpha(df4)
  summary_month_hour <- create_summary_month_hour_alpha(df5)
  
  rbind(summary_ts,summary_const,summary_month,
        summary_hour,summary_month_hour)  %>% rownames_to_column(var = "Height") %>% 
    mutate(Height = Height %>% parse_number()) %>% 
    pivot_longer(-c(Height,Alpha,Method),
                 names_to="Law",values_to="Windspeed") -> summary_tab
  
  summary_tab
  
}

t_tab.fin <- function(df0,ws.option0,wd.option0,ws.bin.width,count_sectors,freq1000, file_name, lat_long_data,scale_factor){
  withProgress(message = 'Generating tab file', value = 0, {
  print("t_tab.fin")
  lat_long_data %>% 
    filter(x == "latitude") -> lat_long_data_lat
  
  if(nrow(lat_long_data_lat) == 0){
    latitude <- 0
  } else {
    lat_long_data_lat %>% 
      pull(y) -> latitude
  }
  
  
  lat_long_data %>% 
    filter(x == "longitude") -> lat_long_data_lng
  
  if(nrow(lat_long_data_lng) == 0){
    longitude <- 0
  } else {
    lat_long_data_lng %>% 
      pull(y) -> longitude
  }
  
  incProgress(0.2, detail = 'Generating tab file')
  
  df0 %>% 
    dplyr::select(c(ws.option0,wd.option0))%>% 
    drop_na() %>% 
    rename("var_ws" = ws.option0,
           "var_wd" = wd.option0) %>% 
    mutate(var_ws = var_ws * scale_factor) %>%
    mutate(var_ws_bin = chop(var_ws, breaks=c(seq(0,30,ws.bin.width)))) %>%
    mutate_at("var_wd", list(ints = ~as.vector(findbin(.,count_sectors)))) %>% 
    left_join(wrb2(count_sectors),by = c("ints"= "name")) %>% 
    as_tibble()->df_binned_data
  
  incProgress(0.4, detail = 'Generating tab file')
  
  wrb2(count_sectors) %>% 
    dplyr::select(bin_label) %>% 
    unique()->temp_bin_label
  
  incProgress(0.6, detail = 'Generating tab file')
  
  df_binned_data %>%
    dplyr::group_by(var_ws_bin,bin_label) %>% 
    summarise(count=n(), .groups = 'drop') %>% 
    ungroup() %>% 
    mutate(occ=count) %>%
    dplyr::select(-count) %>% 
    group_by(var_ws_bin, bin_label) %>% 
    mutate(var_ws_bin = var_ws_bin %>% as.character()) %>% 
    full_join(temp_bin_label) %>% 
    pivot_wider(names_from = "bin_label", values_from = "occ") %>%
    mutate_if(is.numeric, replace_na, 0) ->k1 
  
  incProgress(0.8, detail = 'Generating tab file')
  
  k1 %>% 
    separate(var_ws_bin, into = c("low", "var_ws_bin"), sep = ",") %>% 
    mutate(var_ws_bin = var_ws_bin %>% parse_number() %>% as.character()) %>% 
    dplyr::select(-low) -> k1
  
  temp_bin_label %>%
    mutate(bin_label1=bin_label) %>% 
    separate(bin_label1,into = c("a","b"),sep = "-") %>% 
    mutate(b=b %>% as.numeric()) %>% 
    arrange(b) %>% 
    pull(bin_label)-> order.col  
  
  k1 %>%
    dplyr::select(c("var_ws_bin",order.col)) %>% 
    drop_na(var_ws_bin) ->k1
  
  k1 %>%
    dplyr::select(c("var_ws_bin",order.col)) %>% 
    select_if(is.numeric) %>%
    map_dfc(function(x) (x/sum(x))*1000) %>% 
    mutate_if(is.numeric, replace_na, 0) %>% 
    mutate_if(is.numeric, round, 6)-> k2
  
  k2 <- cbind("var_ws_bin"=k1[["var_ws_bin"]],k2) %>% as_tibble()
  
  ifelse(freq1000==T,k <- k2,k <- k1)
  
  tibble(var_ws_bin = seq(0,30,ws.bin.width) %>% as.character()) %>% 
    slice(-1) -> ws_all_bin
  
  ws_all_bin %>% 
    left_join(k, by = "var_ws_bin") %>% 
    mutate_if(is.numeric, replace_na, 0) -> kbinned
  
  
  df_binned_data %>%
    dplyr::group_by(bin_label) %>% 
    summarise(count=n(), .groups = 'drop') %>% 
    ungroup() %>%
    mutate(per=(round((count/sum(count))*100,6))) %>% 
    dplyr::select(-count) %>% 
    pivot_wider(names_from = bin_label,values_from=per)->k.fin
  
  k.fin %>% 
    bind_rows(kbinned)->l0
  
  l0 %>% select(c("var_ws_bin",order.col)) %>% 
    mutate_if(is.numeric, replace_na, 0) %>% 
    mutate_if(is.numeric, round, 6) -> t_tab_fin
  
  sensor_rename_tab <- function(sensor_name){
    print("sensor_rename_tab")
    sensor_name %>% 
      toupper() %>%
      str_replace_all("_M_S", "") %>%
      str_replace_all("([0-9]+)_([0-9])", ".") %>%
      str_replace_all("_U_00B0", "") %>%
      str_replace_all("_U_FFFD", "") %>%
      str_replace_all("PERCENT", " [%]") %>% 
      str_replace_all("MBAR", " [mbar]") %>%
      str_replace_all("_", "") %>%
      str_replace_all("MEAN", " Mean") %>% 
      str_replace_all("MIN", " Min") %>% 
      str_replace_all("SD", " SD") %>% 
      str_replace_all("HPA", " [hPa]") %>% 
      str_replace_all("]C", "C]") -> new_sensor_name
    return(new_sensor_name)
  }
  
  ws.option0 %>% 
    sensor_rename_tab()  -> ws_clean_name
  
  wd.option0 %>% 
    sensor_rename_tab() -> wd_clean_name 
  
  Sys.time() %>% as.character() -> tab_time
  
  glue::glue("{file_name} | {ws_clean_name} | {wd_clean_name} | Created {tab_time} by Shear tool") -> tab_row1
  
  t_tab_fin %>% 
    dplyr::select(2,3,4) %>% 
    slice(1) -> tab_2row
  
  incProgress(1.0, detail = 'Generating tab file')
  
  tab_2row[1] <- latitude
  tab_2row[2] <- longitude  
  tab_2row[3] <- ws_clean_name %>% parse_number()
  tab_2row %>% 
    mutate(row = 2) -> tab_2row_fin
  
  t_tab_fin %>% 
    dplyr::select(3,4,5) %>% 
    slice(1) -> tab_3row
  
  tab_3row[[1]] <- count_sectors
  tab_3row[[2]] <- 1
  tab_3row[[3]] <- 0
  tab_3row %>% 
    mutate(row = 3) -> tab_3row_fin
  
  tibble(var_ws_bin  = tab_row1 %>% as.character()) %>% 
    mutate(row = 1) %>% 
    full_join(tab_2row_fin) %>% 
    full_join(tab_3row_fin) %>% 
    dplyr::select(-row) %>% 
    full_join(t_tab_fin) -> tab_ws_wd_file
  })
}

create_bymonth_plot_pl <- function(ws_bymonth_filtered,
                                   bymonth_predicted_transposed_filtered,
                                   bymonth_predicted_transposed_filtered_ml,
                                   heights,input.hts_for_computation,
                                   input.select_height,system_name,subtitle_name){
  
  tryCatch({
    print("create_bymonth_plot_pl")
    # ws_bymonth_filtered<-ws_bymonth_filtered %>% mutate(sensors="Existing sensors")
    ws_bymonth_filtered<-ws_bymonth_filtered %>% mutate(sensors="Existing sensors",month = as.factor(month))
    
    
    col_n<-ws_bymonth_filtered %>% pu(month) %>% length()
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(10) -> set_limits
    
    
    bymonth_predicted_transposed_filtered_ml %>% 
      pivot_wider(names_from = "law", values_from = "ws") %>% 
      clean_names() %>% 
      rename(power_law = predicted_wind_speeds_pl,
             log_law = predicted_wind_speeds_ll,) -> df1
    df1 %>% 
      select(-c(time_window_id, month)) %>% 
      pivot_longer(-1) %>% 
      filter(height<= set_limits) %>% 
      pull(value) -> v1
    
    v1[!is.infinite(v1)] %>%
      max(na.rm= TRUE) %>% 
      ceiling() %>% 
      sum(0.5)-> set_x_limits
    
    
    df1 %>% 
      pivot_longer(-c(1:3))-> df1_filtered
    
    n <- df1 %>% pull(month) %>% n_distinct()
    
    df1_filtered$month<-as.factor(df1_filtered$month)
    df1_filtered$name<-as.factor(df1_filtered$name)
    bymonth_predicted_transposed_filtered$law<-as.factor(bymonth_predicted_transposed_filtered$law)
    bymonth_predicted_transposed_filtered$month<-as.factor(bymonth_predicted_transposed_filtered$month)
    df1$month<-as.factor(df1$month)
    ws_bymonth_filtered$sensors<-as.factor(ws_bymonth_filtered$sensors)
    
    df1_filtered %>%
      mutate(name = ifelse(name == "log_law","Log law","Power law")) -> df1_filtered
    
    # bymonth_predicted_transposed_filtered %>% 
    #   filter(law == "Power Law") %>%  select(-month) -> bymonth_predicted_transposed_filtered_power
    # 
    # bymonth_predicted_transposed_filtered %>% 
    #   filter(law == "Log Law") %>% select(-month) -> bymonth_predicted_transposed_filtered_log
    
    bymonth_predicted_transposed_filtered$month <- as.factor(bymonth_predicted_transposed_filtered$month)
    
    bymonth_predicted_transposed_filtered %>% 
      filter(law == "Power Law") -> bymonth_predicted_transposed_filtered_power
    
    bymonth_predicted_transposed_filtered %>% 
      filter(law == "Log Law") -> bymonth_predicted_transposed_filtered_log
    
    df1_filtered %>%
      filter_all(all_vars(!is.infinite(.))) -> df1_filtered
    
    ggplot()+
      geom_line(data= df1_filtered,aes(x= value, y=height, color= month,linetype =name),show.legend = T,
                alpha =0.9)+
      
      geom_point(data = ws_bymonth_filtered,
                 aes(x = ws,
                     y = ht,shape=sensors,
                     color = month ),
                 size = 5,
                 stroke = 1,
                 show.legend = T) +
      geom_point(data = bymonth_predicted_transposed_filtered_power,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color= month),
                 show.legend = T,
                 size = 5)+
      geom_point(data = bymonth_predicted_transposed_filtered_log,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color = month),
                 show.legend = T,
                 size = 5) +
      geom_point(data = bymonth_predicted_transposed_filtered,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color = month),
                 size = 5,
                 show.legend = F, alpha = 0) +
      guides(shape = guide_legend(override.aes = list(linetype = c(0),shape=c(4,2,0),color = c("#808080","#808080","#808080"),size = 3))) +
      guides(linetype = guide_legend(override.aes = list(shape = c(NA,NA)))) +
      guides(color = guide_legend(override.aes = list(shape = c(NA)))) +
      labs(title = system_name,
           subtitle = subtitle_name,
           x = "Mean Wind Speed (m/s)",
           y = "Height Above Ground (m)",shape="",color="Month",linetype =NULL) +
      theme_bw(base_size = 8) +
      scale_y_continuous(expand = c(0,0),breaks = seq(0,set_limits,
                                                      by = 10),
                         limits = c(0,set_limits)) +
      # scale_x_continuous(breaks = seq(0:25),
      #                    limits = c(3,set_x_limits)) +
      scale_x_continuous(expand = c(0,0),breaks = seq(3:plyr::round_any(set_x_limits,accuracy = 1, f = ceiling)),
                         limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
      # guides(shape = guide_legend(title.position = 'right' ,title.hjust = 0.5, order =2, override.aes = 
      #                               list(shape=c(4,2,0)  
      #                                    
      #                               )))+
      # guides(fill = FALSE)+
      # 
      # guides(col = guide_legend(nrow = 6))+
      # 
      # scale_color_manual(values = color_pallete(n))+
      scale_shape_manual(values = c("Existing sensors" = 4, 
                                    "Log Law" = 2, 
                                    "Power Law" = 0))+ 
      theme(panel.grid.major = element_line("gray",
                                            linetype = 1),
            panel.grid.minor = element_line("gray"),
            plot.title = element_blank(),
            plot.subtitle = element_blank(),
            axis.title = element_text(size = 15, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            legend.text = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 16, hjust = 0.5),
            legend.key.size = unit(0.5, "cm"), 
            panel.background = element_rect(fill = "white",colour = "white"),
            plot.background = element_rect(fill = "white",colour = "white")
      )
  },error = function(e){
    print("create_bymonth_plot_pl failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_byhour_plot_pl <- function(ws_byhour_filtered,
                                  byhour_predicted_transposed_filtered,
                                  byhour_predicted_transposed_ml_filtered,
                                  heights,input.hts_for_computation,
                                  input.select_height,system_name,subtitle_name){
  
  tryCatch({
    print("create_byhour_plot_pl")
    #ws_byhour_filtered<-ws_byhour_filtered %>% mutate(sensors="Existing sensors")
    ws_byhour_filtered <- ws_byhour_filtered %>%mutate(sensors = "Existing sensors",hour = as.factor(hour))
    
    col_hour<-ws_byhour_filtered %>% pu(hour) %>% length()
    
    if(col_hour<=12){
      col_n<-col_hour
    }else{
      col_n<-12
    }
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(40) -> set_limits
    
    byhour_predicted_transposed_ml_filtered %>% 
      pivot_wider(names_from = "law", values_from = "ws") %>% 
      clean_names() -> df1
    
    df1 %>% 
      select(-c(time_window_id, hour)) %>% 
      pivot_longer(-1) %>% 
      filter(height<= set_limits) %>% 
      pull(value) -> v1
    
    v1[!is.infinite(v1)] %>% 
      max(na.rm= TRUE) %>% 
      ceiling() %>% 
      sum(2)-> set_x_limits
    
    df1 %>% 
      pivot_longer(-c(1:3))-> df1_filtered
    
    n <- df1 %>% pull(hour) %>% n_distinct()
    
    df1_filtered$hour<-as.factor(df1_filtered$hour)
    df1_filtered$name<-as.factor(df1_filtered$name)
    byhour_predicted_transposed_filtered$law<-as.factor(byhour_predicted_transposed_filtered$law)
    byhour_predicted_transposed_filtered$hour<-as.factor(byhour_predicted_transposed_filtered$hour)
    df1$hour<-as.factor(df1$hour)
    ws_byhour_filtered$sensors<-as.factor(ws_byhour_filtered$sensors)
    
    df1_filtered %>%
      mutate(name = ifelse(name == "log_law","Log law","Power law")) -> df1_filtered
    
    # byhour_predicted_transposed_filtered %>% 
    #   filter(law == "Power Law") %>%  select(-hour) -> byhour_predicted_transposed_filtered_power
    # 
    # byhour_predicted_transposed_filtered %>% 
    #   filter(law == "Log Law") %>% select(-hour) -> byhour_predicted_transposed_filtered_log
    
    # Ensure 'hour' is a factor for coloring/grouping
    byhour_predicted_transposed_filtered$hour <- as.factor(byhour_predicted_transposed_filtered$hour)
    
    # Filter by law type without dropping the 'hour' column
    byhour_predicted_transposed_filtered %>%
      filter(law == "Power Law") -> byhour_predicted_transposed_filtered_power
    
    byhour_predicted_transposed_filtered %>%
      filter(law == "Log Law") -> byhour_predicted_transposed_filtered_log
    
    
    df1_filtered %>%
      filter_all(all_vars(!is.infinite(.))) -> df1_filtered
    
    ggplot()+
      geom_line(data= df1_filtered,aes(x= value, y=height, color= hour,linetype =name),show.legend = T,
                alpha =0.9)+
      geom_point(data = ws_byhour_filtered,
                 aes(x = ws,
                     y = ht,shape=sensors,
                     color = hour),
                 size = 5, 
                 stroke = 1,
                 show.legend = T) +
      geom_point(data = byhour_predicted_transposed_filtered_power,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color= hour),
                 show.legend = T,
                 size = 5)+
      geom_point(data = byhour_predicted_transposed_filtered_log,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color =hour),
                 show.legend = T,
                 size = 5) +
      geom_point(data = byhour_predicted_transposed_filtered,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color = hour),
                 show.legend = F, alpha = 0,
                 size = 5) +
      # guides(shape = guide_legend(override.aes = list(linetype = c(0),shape=c(4,2,0),color = c("#808080","#1B9E77","#D95F02"),size = 3))) +
      guides(shape = guide_legend(override.aes = list(linetype = c(0),shape=c(4,2,0),color = c("#808080","#808080","#808080"),size = 3))) +
      
      guides(linetype = guide_legend(override.aes = list(shape = c(NA,NA)))) +
      guides(color = guide_legend(override.aes = list(shape = c(NA)))) +
      # theme(legend.title.align=0.5)+
      labs(title = system_name,
           subtitle = subtitle_name,
           x = "Mean Wind Speed (m/s)",
           y = "Height Above Ground (m)",shape="",color="Hour",linetype =NULL) +
      theme_bw(base_size = 8) +
      scale_y_continuous(expand = c(0,0),breaks = seq(0,set_limits,
                                                      by = 10),
                         limits = c(0,set_limits)) +
      # scale_x_continuous(breaks = seq(0:25),
      #                    limits = c(3,set_x_limits)) +
      scale_x_continuous(expand = c(0,0), breaks = seq(3:25),
                         limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
      # guides(shape = guide_legend(title.position = 'right' ,title.hjust = 0.5, order = 2, override.aes = 
      #                               list(shape=c(4,2,0) 
      #                                    
      #                               )))+
      # guides(fill = FALSE)+
      # guides(col = guide_legend(nrow = 12))+
      # scale_color_manual(values = color_pallete(n))+
      scale_shape_manual(values = c("Existing sensors" = 4, 
                                    "Log Law" = 2, 
                                    "Power Law" = 0))+ 
      
      theme(panel.grid.major = element_line("gray",
                                            linetype = 1),
            panel.grid.minor = element_line("gray"),
            plot.title = element_blank(),
            plot.subtitle = element_blank(),
            axis.title = element_text(size = 15, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            
            legend.text = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 16, hjust = 0.5),
            legend.key.size = unit(0.5, "cm") ,
            panel.background = element_rect(fill = "white",colour = "white"),
            plot.background = element_rect(fill = "white",colour = "white"),
            legend.position = "right"
      ) 
    # + theme( legend.position = c(1,1))
  },error = function(e){
    print("create_byhour_plot_pl failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  }) 
}

create_bydirection_plot_pl <- function(ws_bydirection_filtered,
                                       bydirection_predicted_transposed_filtered,
                                       bydirection_predicted_transposed_filtered_ml,
                                       heights,input.hts_for_computation,
                                       input.select_height,system_name,subtitle_name){
  tryCatch({
    print("create_bydirection_plot_pl")
    #ws_bydirection_filtered<-ws_bydirection_filtered %>% mutate(sensors="Existing sensors")
    ws_bydirection_filtered <- ws_bydirection_filtered %>%
      mutate(sensors = "Existing sensors",direction = as.factor(direction))
    col_direction<-ws_bydirection_filtered %>% pu(direction) %>% length()
    
    
    if(col_direction<=12){
      col_n<-col_direction
    }else{
      col_n<-12
    }
    
    max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(20) -> set_limits
    
    bydirection_predicted_transposed_filtered_ml %>% 
      pivot_wider(names_from = "law", values_from = "ws") %>% 
      rename(power_law = predicted_wind_speeds_pl,
             log_law = predicted_wind_speeds_ll) %>% 
      clean_names()  -> df1
    df1 %>% 
      select(-c(direction_id, direction)) %>% 
      pivot_longer(-1) %>% 
      filter(height<= set_limits & value != Inf) %>% 
      pull(value) -> v1 
    
    v1[!is.infinite(v1)] %>% 
      max(na.rm= TRUE) %>% 
      ceiling() %>%
      sum(2)-> set_x_limits
    if(set_x_limits > 25){
      set_x_limits <- 25
    }
    n <- df1 %>% pull(direction) %>% n_distinct()
    # df1 %>% 
    #   mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
    #                                                      "SE","SSE","S","SSW","SW","WSW",
    #                                                      "W","WNW","NW","NNW"))) %>% arrange(direction) -> df1
    df1 %>% 
      pivot_longer(-c(1:3)) -> df1_filtered
    # filter(value>0) -> df1_filtered
    
    
    df1_filtered %>%
      mutate(name = ifelse(name == "log_law","Log law","Power law")) -> df1_filtered
    df1_filtered$direction<-as.factor(df1_filtered$direction)
    df1_filtered$name<-as.factor(df1_filtered$name)
    bydirection_predicted_transposed_filtered$law<-as.factor(bydirection_predicted_transposed_filtered$law)
    bydirection_predicted_transposed_filtered$direction<-as.factor(
      bydirection_predicted_transposed_filtered$direction)
    df1$direction<-as.factor(df1$direction)
    ws_bydirection_filtered$sensors<-as.factor(ws_bydirection_filtered$sensors)
    
    
    # bydirection_predicted_transposed_filtered %>% 
    #   filter(law == "Power Law") %>%  select(-direction) -> bydirection_predicted_transposed_filtered_power
    # 
    # bydirection_predicted_transposed_filtered %>% 
    #   filter(law == "Log Law") %>% select(-direction) -> bydirection_predicted_transposed_filtered_log
    
    # Ensure 'direction' is a factor (if not already)
    bydirection_predicted_transposed_filtered$direction <- as.factor(bydirection_predicted_transposed_filtered$direction)
    
    # Filter Power Law rows
    bydirection_predicted_transposed_filtered %>%
      filter(law == "Power Law") -> bydirection_predicted_transposed_filtered_power
    
    # Filter Log Law rows
    bydirection_predicted_transposed_filtered %>%
      filter(law == "Log Law") -> bydirection_predicted_transposed_filtered_log
    
    
    df1_filtered %>% 
      mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                         "SE","SSE","S","SSW","SW","WSW",
                                                         "W","WNW","NW","NNW"))) %>% arrange(direction) ->df1_filtered
    bydirection_predicted_transposed_filtered %>% 
      mutate(direction = direction %>% factor(levels = c("N","NNE","NE","ENE","E","ESE",
                                                         "SE","SSE","S","SSW","SW","WSW",
                                                         "W","WNW","NW","NNW"))) %>% arrange(direction) ->bydirection_predicted_transposed_filtered
    df1_filtered %>%
      filter_all(all_vars(!is.infinite(.))) -> df1_filtered
    
    present_dirs <- unique(c(
      as.character(df1_filtered$direction),
      as.character(ws_bydirection_filtered$direction),
      as.character(bydirection_predicted_transposed_filtered$direction)
    ))
    present_dirs <- present_dirs[!is.na(present_dirs)]
    
    ggplot()+
      geom_line(data= df1_filtered,aes(x= value, y=height, color= direction,linetype = name),show.legend = T,
                alpha =0.9)+
      
      geom_point(data = ws_bydirection_filtered,
                 aes(x = ws,
                     y = ht,shape=sensors,
                     color = direction),
                 size = 5, 
                 stroke = 1,
                 show.legend = T) +
      geom_point(data = bydirection_predicted_transposed_filtered_power,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color= direction),
                 show.legend = T,
                 size = 5)+
      geom_point(data = bydirection_predicted_transposed_filtered_log,
                 aes(x = ws,
                     y = height,
                     shape = law,
                     color = direction),
                 show.legend = F,
                 size = 5) +
      geom_point(data = bydirection_predicted_transposed_filtered,
                 aes(x = ws,
                     y = height,
                     color=direction),
                 show.legend = T, alpha = 0,
                 size = 5) +
      guides(linetype = guide_legend(override.aes = list(shape = c(NA,NA)))) +
      guides(color = guide_legend(override.aes = list(shape = c(NA)))) +
      guides(shape = guide_legend(override.aes = list(linetype = c(0),color = c("#808080","#808080","#808080"),shape=c(4,2,0),size = 3))) +
      labs(title = system_name,
           subtitle = subtitle_name,
           x = "Mean Wind Speed (m/s)",
           y = "Height Above Ground (m)",shape="",color="Direction",linetype =NULL) +
      theme_bw(base_size = 8) +
      scale_y_continuous(expand = c(0, 0),breaks = seq(0,set_limits,
                                                       by = 10),
                         limits = c(0,set_limits)) +
      # scale_x_continuous(breaks = seq(0:25),
      #                    limits = c(0,set_x_limits)) +
      scale_x_continuous(expand = c(0,0), breaks = seq(3:25),
                         limits = c(3,plyr::round_any(set_x_limits,accuracy = 1, f = ceiling))) +
      # guides(shape = guide_legend(title.position = 'right' ,title.hjust = 0.5, order = 2, 
      #                             override.aes = list(shape=c(4,2,0),color = c("#7570B3","#1B9E77","#D95F02")  
      #                             ))) +
      # guides(fill = FALSE)+
      # guides(color = guide_legend(order = 2,nrow=6,override.aes = list(alpha = 1))) +
      # # guides(col = guide_legend(nrow = 8)) +
      # 
      # scale_color_manual(values = color_pallete(n)) +
      scale_shape_manual(values = c("Existing sensors" = 4, 
                                    "Log Law" = 2, 
                                    "Power Law" = 0))+ 
      scale_color_manual(
        values = c(
          "N"   = "#E41A1C",  # Red
          "NNE" = "#377EB8",  # Blue
          "NE"  = "#4DAF4A",  # Green
          "ENE" = "#984EA3",  # Purple
          "E"   = "#FF7F00",  # Orange
          "ESE" = "#FFFF33",  # Yellow
          "SE"  = "#A65628",  # Brown
          "SSE" = "#F781BF",  # Pink
          "S"   = "#999999",  # Grey
          "SSW" = "#1B9E77",  # Teal
          "SW"  = "#D95F02",  # Dark Orange
          "WSW" = "#7570B3",  # Violet
          "W"   = "#E7298A",  # Magenta
          "WNW" = "#66A61E",  # Olive Green
          "NW"  = "#E6AB02",  # Mustard
          "NNW" = "#A6761D"   # Dark Brown
        ),
        breaks = present_dirs,
        drop = TRUE
      )+
      
      theme(panel.grid.major = element_line("gray",
                                            linetype = 1),
            panel.grid.minor = element_line("gray"),
            plot.title = element_blank(),
            plot.subtitle = element_blank(),
            axis.title = element_text(size = 15, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            legend.text = element_text(face = "bold", size = 8),
            legend.title = element_text(face = "bold", size = 12, hjust = 0.5),
            legend.key.size = unit(0.5, "cm"),
            legend.position = "right",
            panel.background = element_rect(fill = "white",colour = "white"),
            plot.background = element_rect(fill = "white",colour = "white")
      )
  },error = function(e){
    print("create_bydirection_plot_pl failed")
    cat("ERROR :",conditionMessage(e), "\n")
    
    no_data_plot()
  })
}

create_summary_const_pl <- function(df){
  print("create_summary_const_pl")
  df %>% 
    select(starts_with("ws_pl")) %>%
    summarise_all(mean, na.rm = TRUE) %>%
    round(6)-> const_summary_table
  const_summary_table %>%
    select(starts_with("ws_pl")) %>%  
    t() -> summary_const
  colnames(summary_const) <- c("Power")
  summary_const
}

create_value_box_ws_pl <- function(df1,
                                   input.select_height){
  print("create_value_box_ws_pl")
  df1 %>% 
    select(-(all_of(contains("ll")))) ->df  
  
  c_s <- create_summary_const(df)
  c_s %>% 
    mutate(`Height[m]`= name %>% parse_number()) %>% 
    mutate(Law = ifelse(name %>% str_detect("pl"),"power","log")) %>% 
    mutate(`Windspeed[m/s]`=mean_ws %>% round(6)) %>%  
    dplyr::select(-c(name,mean_ws) )%>% 
    dplyr::select(2,1,3) %>% 
    arrange(desc(Law)) %>%
    setnames(old = c("Law", "Height[m]", "Windspeed[m/s]"), 
             new = c("Law","Height [m]", "Windspeed [m/s]")) -> df
  df %>% 
    mutate(Law=Law %>% str_to_title())->df
  if(nrow(df)>14){
    dom_var <- 'tp'
  }else{
    dom_var <- 't'
  }
  
  df %>% 
    datatable(
      rownames = F,
      colnames = c("Law",'Height [M]','Mean [m/s]'),
      options = list(dom = dom_var,pageLength = 15,
                     scrollX = TRUE,
                     lengthChange = FALSE,
                     columnDefs = list(list(className = 'dt-center', targets = "_all")),
                     autoWidth = FALSE)
    ) %>%
    formatRound(c(3), 3) %>%
    
    formatStyle(fontSize = "8pt", "Law",
                fontWeight = 'bold',
                fontFamily="Verdana",
                backgroundColor = styleEqual(c("power", "log"),
                                             c("#FAEBEB", "#F38F8F"))) %>%
    formatStyle(fontSize = "8pt", "Height [m]",
                `text-align` = 'center',
                fontFamily="Verdana",
                fontWeight = 'bold') %>%
    formatStyle(fontSize = "8pt", 
                "Windspeed [m/s]",
                `text-align` = 'center',
                fontFamily="Verdana",
                fontWeight = 'bold',
                background = styleColorBar(stylecolorlimit(df$`Windspeed [m/s]`), 'lightblue', angle = -90),
                backgroundSize = '98 80%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center'
    ) 
}

month_size_df <- function(){
  print("month_size_df")
  tibble(month = month.abb,
         month_size = c(31, 28.24, 31, 30,
                        31, 30, 31, 31,
                        30, 31, 30, 31))
  
}

get_tab_alldata_power_law <- function(data_momm, summary_ht){
  print("get_tab_alldata_power_law")
  data_momm %>%
    rename("ws" = paste0("ws_pl_",summary_ht,"_m_s")) %>% 
    mutate(year = date_time %>% lubridate::year()) %>%
    mutate(month = date_time %>% lubridate::month(label = T)) %>%
    group_by(month) %>%
    summarise(mean = ws %>% mean(na.rm = T),
              vdp = length(which(!is.na(ws)))) %>%
    ungroup() %>%
    mutate(valid_days = vdp/144) %>%
    left_join(month_size_df(), by = "month") %>%
    mutate(cf = valid_days/month_size) %>%
    mutate(cf = ifelse(cf > 1,1,cf)) %>%
    mutate(month_size_cf = month_size*cf) %>%
    mutate(monthsize_x_mean = month_size * mean) %>%
    mutate(monthsize_x_cf_mean = month_size * mean * cf)
}

get_tab_alldata_log_law <- function(data_momm, summary_ht){
  print("get_tab_alldata_log_law")
  data_momm %>%
    rename("ws" = paste0("ws_ll_",summary_ht,"_m_s")) %>% 
    mutate(year = date_time %>% lubridate::year()) %>%
    mutate(month = date_time %>% lubridate::month(label = T)) %>%
    group_by(month) %>%
    summarise(mean = ws %>% mean(na.rm = T),
              vdp = length(which(!is.na(ws)))) %>%
    ungroup() %>%
    mutate(valid_days = vdp/144) %>%
    left_join(month_size_df(), by = "month") %>%
    mutate(cf = valid_days/month_size) %>%
    mutate(cf = ifelse(cf > 1,1,cf)) %>%
    mutate(month_size_cf = month_size*cf) %>%
    mutate(monthsize_x_mean = month_size * mean) %>%
    mutate(monthsize_x_cf_mean = month_size * mean * cf)
}

get_method_momm <- function(tab_alldata){
  print("get_method_momm")
  tab_alldata %>%
    select(vdp) %>%
    pull() %>%
    sum(na.rm = TRUE)->ts_cal 
  
  
  tab_alldata %>%
    pull(month_size) %>%
    sum(na.rm = TRUE) -> total_month_size
  
  tab_alldata %>%
    pull(month_size_cf) %>%
    sum(na.rm = TRUE) -> total_month_size_cf
  
  tab_alldata %>%
    pull(monthsize_x_mean) %>%
    sum(na.rm = TRUE) -> total_monthsize_x_mean
  
  
  tab_alldata %>%
    pull(monthsize_x_cf_mean) %>%
    sum(na.rm = TRUE) -> total_monthsize_x_cf_mean
  
  
  total_monthsize_x_mean/total_month_size -> momm_without_cf
  
  total_monthsize_x_cf_mean/total_month_size_cf -> momm_with_cf
  return(momm_with_cf)
}


get_ws_for_all_ht <- function(cols){
  print("get_ws_for_all_ht")
  
  cols %>% 
    enframe(value = "ws") %>%
    mutate(ws_det = str_detect(ws, "vws")) %>%
    filter(ws_det == F) %>%
    mutate(ws_det = str_detect(ws, "ws")) %>%
    filter(ws_det == T) %>%
    mutate(ws_det = str_detect(ws, "min|max|avg|sd")) %>%
    filter(ws_det == F) %>%
    mutate(dig = ws %>% parse_number()) %>%
    group_by(dig) %>%
    mutate(wscount = n()) %>%
    ungroup() %>%
    mutate(det = ws %>% detect_sensor_type()) %>%
    filter(det == F | wscount == 1) %>%
    dplyr::select(ws, dig) %>% 
    pull(ws)
}


modalActionButton <- function(inputId, label, icon = NULL, width = NULL, ...) {
  print("modalActionButton")
  value <- restoreInput(id = inputId, default = NULL)
  tags$button(id = inputId, type = "button", style = if (!is.null(width)) 
    paste0("width: ", validateCssUnit(width), ";"), type = "button", 
    class = "btn btn-default action-button", `data-dismiss` = "modal", `data-val` = value, 
    list(shiny:::validateIcon(icon), label), ...)
  
}

momm_calculation <- function(wsname, data){
  print("momm_calculation")
  
  data %>% 
    pull(wsname) %>% 
    mean(na.rm = T) -> simple_mean
  
  
  tibble(month = month.abb,
         month_size = c(31, 28.24, 31, 30,
                        31, 30, 31, 31,
                        30, 31, 30, 31)) -> month_size_df
  
  data %>% 
    rename("ws" = wsname) %>% 
    mutate(year = date_time %>% lubridate::year()) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    group_by(month) %>% 
    summarise(mean = ws %>% mean(na.rm = T),
              vdp = length(which(!is.na(ws))), .groups = 'drop') %>% 
    ungroup() %>% 
    mutate(valid_days = vdp/144) %>% 
    left_join(month_size_df, by = "month") %>% 
    mutate(cf = valid_days/month_size) %>% 
    mutate(cf = ifelse(cf > 1,1,cf)) %>% 
    mutate(month_size_cf = month_size*cf) %>% 
    mutate(monthsize_x_mean = month_size * mean) %>% 
    mutate(monthsize_x_cf_mean = month_size * mean * cf) -> tab_alldata
  
  tab_alldata %>% 
    pull(month_size) %>% 
    sum(na.rm = T) -> total_month_size
  
  tab_alldata %>% 
    pull(month_size_cf) %>% 
    sum(na.rm = T) -> total_month_size_cf
  
  tab_alldata %>% 
    pull(monthsize_x_mean) %>% 
    sum(na.rm = T) -> total_monthsize_x_mean
  
  
  tab_alldata %>% 
    pull(monthsize_x_cf_mean) %>% 
    sum(na.rm = T) -> total_monthsize_x_cf_mean
  
  
  total_monthsize_x_cf_mean/total_month_size_cf -> momm_with_cf
  
  tibble(x = momm_with_cf) -> mommdat
  colnames(mommdat) <- wsname
  mommdat
}


predict_constant_ws <- function(newht, df, alpha, optimal_ht) {
  print("predict_constant_ws")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  df %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht)) %>% 
    mutate(alpha = alpha) -> constant_data 
  
  
  newht %>% 
    map_dfc(add_col_to_df, 
            constant_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "alpha") %>% 
    as_tibble() 
  
}

predict_constant_ws_log_law <- function(newht, df, z0, optimal_ht) {
  
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  df %>%
    as_tibble() %>%
    dplyr::select(c("date_time", near_ht)) %>%
    mutate (z0 = z0) -> constant_data
  
  
  newht %>%
    map_dfc(add_col_to_df_log_law,
            constant_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "z0") %>%
    as_tibble()
  
}



predict_ts_ws <- function(newht, df, optimal_ht) {
  print("predict_ts_ws")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  df %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht, "ts_alpha_pl_capped")) -> ts_data
  
  
  newht %>% 
    map_dfc(add_col_to_df, 
            ts_data,
            near_ht,
            near_ht %>%
              parse_number(),
            "ts_alpha_pl_capped") %>% 
    as_tibble() 
  
}

predict_month_ws <- function(newht, winddata, alphadf, optimal_ht) {
  print("predict_month_ws")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  winddata %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht)) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    left_join(alphadf) -> month_data
  
  
  newht %>% 
    map_dfc(add_col_to_df, 
            month_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "bymonth_alpha_pl") %>% 
    as_tibble() -> predicted_data
  
}

predict_month_ws_log_law <- function(newht, winddata, z0df, optimal_ht) {
  print("predict_month_ws_log_law")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  winddata %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht)) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    left_join(z0df) -> month_data
  
  
  newht %>% 
    map_dfc(add_col_to_df_log_law, 
            month_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "bymonth_z0_ll") %>% 
    as_tibble() -> predicted_data
  
}


predict_hour_ws <- function(newht, winddata, alphadf, optimal_ht) {
  print("predict_hour_ws")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  winddata %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht)) %>% 
    mutate(hour = date_time %>% lubridate::hour()) %>% 
    left_join(alphadf) -> hour_data
  
  
  newht %>% 
    map_dfc(add_col_to_df, 
            hour_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "byhour_alpha_pl_capped") %>% 
    as_tibble() -> predicted_data
  
}


predict_hour_ws_log_law <- function(newht, winddata, z0df, optimal_ht) {
  print("predict_hour_ws_log_law")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  winddata %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht)) %>% 
    mutate(hour = date_time %>% lubridate::hour()) %>% 
    left_join(z0df) -> hour_data
  
  
  newht %>% 
    map_dfc(add_col_to_df_log_law, 
            hour_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "byhour_z0_ll_capped") %>% 
    as_tibble() -> predicted_data
  
}




predict_monthhour_ws <- function(newht, winddata, alphadf, optimal_ht) {
  print("predict_monthhour_ws")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  winddata %>%  
    as_tibble() %>% 
    dplyr::select(c("date_time", near_ht)) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    mutate(hour = date_time %>% lubridate::hour()) %>% 
    left_join(alphadf, by = c("month", "hour")) -> month_hour_data
  
  
  newht %>% 
    map_dfc(add_col_to_df, 
            month_hour_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "by_month_hour_alpha_pl_capped") %>% 
    as_tibble() -> predicted_data
  
}


predict_direction_ws <- function(newht, winddata, alphadf, optimal_ht) {
  print("predict_direction_ws")
  optimal_ht %>% 
    filter(input_heights == newht) %>% 
    pull(nearest_override_sensor_heights_colname) %>% 
    unique() -> near_ht
  
  winddata %>%  
    as_tibble() %>% 
    dplyr::select(c("wd", near_ht)) %>% 
    rename("WD" = "wd") %>% 
    mutate(
      direction = case_when(
        WD >= 0 & WD < 11.25 ~ "N",
        WD >= 11.25 & WD < 33.75 ~ "NNE",
        WD >= 33.75 & WD < 56.25 ~ "NE",
        WD >= 56.25 & WD < 78.75 ~ "ENE",
        WD >= 78.75 & WD < 101.25 ~ "E",
        WD >= 101.25 & WD < 123.75 ~ "ESE",
        WD >= 123.75 & WD < 146.25 ~ "SE",
        WD >= 146.25 & WD < 168.75 ~ "SSE",
        WD >= 168.75 & WD < 191.25 ~ "S",
        WD >= 191.25 & WD < 213.75 ~ "SSW",
        WD >= 213.75 & WD < 236.25 ~ "SW",
        WD >= 236.25 & WD < 258.75 ~ "WSW",
        WD >= 258.75 & WD < 281.25 ~ "W",
        WD >= 281.25 & WD < 303.75 ~ "WNW",
        WD >= 303.75 & WD < 326.25 ~ "NW",
        WD >= 326.25 & WD < 348.75 ~ "NNW",
        WD >= 348.75 & WD <= 360 ~ "N",
        WD %>% is.na() ~ "NA",
        TRUE     ~ "NA"
      )
    ) %>% 
    left_join(alphadf) -> month_hour_data
  
  
  newht %>% 
    map_dfc(add_col_to_df, 
            month_hour_data,
            near_ht,
            near_ht %>% 
              parse_number(),
            "bydirection_alpha_pl_capped") %>% 
    as_tibble() -> predicted_data
  
}

sensor_clean_name<-function(x){
  x %>% parse_number()->x_height
  if(str_detect(x, "A|B|C|D|E|N|L|M|S|NE|NW|SE|SW|E|W|NNE|SYN|NNW|SSE|SSW|ENE|ESE|WSW|WNW")){
    x %>% 
      str_replace_all("[:digit:][:digit:][:digit:]|[:digit:][:digit:]",paste0(" ",x_height," ")) %>% 
      make_clean_names() -> sensor_name
  }else{
    x %>% 
      str_replace_all("[:digit:][:digit:][:digit:]|[:digit:][:digit:]",paste0(" ",x_height)) %>% 
      make_clean_names() -> sensor_name
  }
  return(sensor_name)
}

#Renames cleaned names to original names
sensor_rename <- function(sensor_name){
  sensor_name %>% 
    toupper() %>%
    str_replace_all("([0-9]+)_([0-9])", "\\1.\\2") %>% 
    str_replace_all("M/S","m/s") %>%
    str_replace_all("_M_S", " [m/s]") %>%
    str_replace_all("_U_00B0", " [\u00b0]") %>%
    str_replace_all("_U_FFFD", " [\u00b0]") %>%
    str_replace_all("PERCENT", " [%]") %>% 
    str_replace_all("MBAR", " [mbar]") %>%
    str_replace_all("_", "") %>%
    str_replace_all("MEAN", " Mean") %>% 
    str_replace_all("MIN", " Min") %>% 
    str_replace_all("SD", " SD") %>% 
    str_replace_all("HPA", " [mbar]") %>%
    str_replace_all("KPA", " [mbar]") %>%
    str_replace_all("]C", "C]") -> new_sensor_name
  return(new_sensor_name)
}

# Camel casing function(with . in between two words)
camel <- function(x){
  capit <- function(x) paste0(toupper(substring(x, 1, 1)), substring(x, 2, nchar(x)))
  sapply(strsplit(x, "\\."), function(x) paste(capit(x), collapse=" "))
}

ws_constant_for_diff_combs <- function(winddata_mean_constant_for_diff_combs){
  print("ws_constant")
  
  winddata_mean_constant_for_diff_combs %>% 
    pivot_longer(-c(ts,time_window_id), 
                 names_to = "sensor", 
                 values_to = "ws") %>% 
    separate(sensor, 
             into = c("c1","ht","stat","m","s"), 
             sep = "_", 
             convert = TRUE) %>%
  
    dplyr::select(-c(c1,stat,m,s)) %>% 
    mutate(x = log(ht),
           yp = log(ws)) %>% distinct(ht, .keep_all = TRUE)
}


winddata_mean_constant_for_diff_combs <- function(winddata_mean){
  print("winddata_mean_constant")
  
  winddata_mean  %>% 
    as_tibble() %>% 
    dplyr::select(-c(time_window_id,contains("WD"))) -> winddata_momm
  
  
  winddata_momm %>% 
    dplyr::select(1,2) -> tabdata
  
  winddata_momm %>% 
    dplyr::select(-1) %>% 
    colnames() -> wscolsnames
  
  wscolsnames %>% 
    map_dfc(momm_calculation, winddata_momm) %>% 
    mutate(ts = 1) %>% 
    mutate(time_window_id = 1) -> constant_momm
  constant_momm
}



winddata_mean_for_diff_combs <- function(array_to_use,winddata_mean0){
  print("winddata_mean")
  
  print("winddata_mean start")
  
  
  
  winddata_mean0 %>% 
    colnames() -> wscols
  
  wscols %>% 
    enframe() %>% 
    mutate(dig = parse_number(value)) %>% 
    # drop_na() %>%
    
    group_by(dig) %>% 
    mutate(count = n()) %>% 
    filter(dig %in% array_to_use) %>% 
    ungroup() %>% 
    pull(value)-> array_to_use
  
  wscols %>% 
    enframe() %>% 
    filter(value %in% array_to_use) -> check_data
  if(nrow(check_data) == length(array_to_use)){
    
   winddata_mean0 %>%
      dplyr::select(c(date_time,
                      all_of(array_to_use),contains("wd"))) %>%
      # drop_na(-c(contains("wd"))) %>%
      arrange(date_time) %>%
      mutate(time_window_id = row_number()) %>%
      rename("WD" = all_of(starts_with("wd"))) -> wsmean
  } else {
    tibble() -> wsmean
  }
  print("winddata_mean end")
  wsmean
  
}


t_tab.fin_deasoned <- function(df0,ws.option0,wd.option0,ws.bin.width,count_sectors,freq1000, file_name, lat_long_data,scale_factor){
  withProgress(message = 'Generating tab file', value = 0, {
  print("t_tab.fin")
  lat_long_data %>% 
    filter(x == "latitude") -> lat_long_data_lat
  
  if(nrow(lat_long_data_lat) == 0){
    latitude <- 0
  } else {
    lat_long_data_lat %>% 
      pull(y) -> latitude
  }
  
  
  lat_long_data %>% 
    filter(x == "longitude") -> lat_long_data_lng
  
  if(nrow(lat_long_data_lng) == 0){
    longitude <- 0
  } else {
    lat_long_data_lng %>% 
      pull(y) -> longitude
  }
  
  incProgress(0.2, detail = 'Generating tab file')
  
  df0 %>% 
    dplyr::select(date_time,c(ws.option0,wd.option0))%>% 
    drop_na() %>% 
    rename("var_ws" = ws.option0,
           "var_wd" = wd.option0) %>% 
    mutate(var_ws = var_ws * scale_factor) %>%
    mutate(month = date_time %>% lubridate::month()) %>%
    mutate(day = date_time %>% lubridate::day()) %>%
    mutate(hour = date_time %>% lubridate::hour()) %>%
    mutate(min = date_time %>% lubridate::minute()) %>%
    mutate(comb = paste(month,day, hour, min, sep = "-")) %>%
    group_by(comb) %>%
    mutate(count = n()) %>%
    mutate(n1 = 1/count) -> oo
  
  incProgress(0.4, detail = 'Generating tab file')
  
  ws.bin.width <- 0.5
  oo %>%   
    mutate(var_ws_bin = chop(var_ws, breaks=c(seq(0,30,ws.bin.width)))) -> lp1
  
  # count_sectors <-16
  
  incProgress(0.6, detail = 'Generating tab file')
  
  lp1 %>% 
    mutate_at("var_wd", list(ints = ~as.vector(findbin(.,count_sectors)))) %>% 
    left_join(wrb2(count_sectors),by = c("ints"= "name")) %>% 
    as_tibble()->df_binned_data
  
  wrb2(count_sectors) %>% 
    dplyr::select(bin_label) %>% 
    unique()->temp_bin_label
  
  df_binned_data %>%
    dplyr::group_by(var_ws_bin,bin_label) %>% 
    summarise(count=n1 %>% sum(na.rm=T), .groups = 'drop') %>% 
    ungroup() %>% 
    mutate(occ=count) %>%
    dplyr::select(-count) %>% 
    group_by(var_ws_bin, bin_label) %>% 
    mutate(var_ws_bin = var_ws_bin %>% as.character()) %>% 
    full_join(temp_bin_label) %>% 
    pivot_wider(names_from = "bin_label", values_from = "occ") %>%
    mutate_if(is.numeric, replace_na, 0) ->k1 
  
  incProgress(0.8, detail = 'Generating tab file')
  
  k1 %>% 
    separate(var_ws_bin, into = c("low", "var_ws_bin"), sep = ",") %>% 
    mutate(var_ws_bin = var_ws_bin %>% parse_number() %>% as.character()) %>% 
    dplyr::select(-low) -> k1
  
  temp_bin_label %>%
    mutate(bin_label1=bin_label) %>% 
    separate(bin_label1,into = c("a","b"),sep = "-") %>% 
    mutate(b=b %>% as.numeric()) %>% 
    arrange(b) %>% 
    pull(bin_label)-> order.col  
  
  k1 %>%
    dplyr::select(c("var_ws_bin",order.col)) %>% 
    drop_na(var_ws_bin) ->k1
  
  k1 %>%
    dplyr::select(c("var_ws_bin",order.col)) %>% 
    select_if(is.numeric) %>%
    map_dfc(function(x) (x/sum(x))*1000) %>% 
    mutate_if(is.numeric, replace_na, 0) %>% 
    mutate_if(is.numeric, round, 6)-> k2
  
  k2 <- cbind("var_ws_bin"=k1[["var_ws_bin"]],k2) %>% as_tibble()
  
  ifelse(freq1000==T,k <- k2,k <- k1)
  
  tibble(var_ws_bin = seq(0,30,ws.bin.width) %>% as.character()) %>% 
    slice(-1) -> ws_all_bin
  
  ws_all_bin %>% 
    left_join(k, by = "var_ws_bin") %>% 
    mutate_if(is.numeric, replace_na, 0) -> kbinned
  
  
  df_binned_data %>%
    dplyr::group_by(bin_label) %>% 
    dplyr::summarise(count=n1 %>% sum(na.rm=T)) %>% 
    ungroup() %>%
    mutate(per=(round((count/sum(count))*100,6))) %>% 
    dplyr::select(-count) %>% 
    pivot_wider(names_from = bin_label,values_from=per)->k.fin
  
  k.fin %>% 
    bind_rows(kbinned)->l0
  
  l0 %>% select(c("var_ws_bin",order.col)) %>% 
    mutate_if(is.numeric, replace_na, 0) %>% 
    mutate_if(is.numeric, round, 6) -> t_tab_fin
  
  sensor_rename_tab <- function(sensor_name){
    print("sensor_rename_tab")
    sensor_name %>% 
      toupper() %>%
      str_replace_all("_M_S", "") %>%
      str_replace_all("([0-9]+)_([0-9])", ".") %>%
      str_replace_all("_U_00B0", "") %>%
      str_replace_all("_U_FFFD", "") %>%
      str_replace_all("PERCENT", " [%]") %>% 
      str_replace_all("MBAR", " [mbar]") %>%
      str_replace_all("_", "") %>%
      str_replace_all("MEAN", " Mean") %>% 
      str_replace_all("MIN", " Min") %>% 
      str_replace_all("SD", " SD") %>% 
      str_replace_all("HPA", " [hPa]") %>% 
      str_replace_all("]C", "C]") -> new_sensor_name
    return(new_sensor_name)
  }
  
  ws.option0 %>% 
    sensor_rename_tab()  -> ws_clean_name
  
  wd.option0 %>% 
    sensor_rename_tab() -> wd_clean_name 
  
  Sys.time() %>% as.character() -> tab_time
  
  glue::glue("{file_name} | {ws_clean_name} | {wd_clean_name} | Created {tab_time} by Shear tool (Deseasoned)") -> tab_row1
  
  t_tab_fin %>% 
    dplyr::select(2,3,4) %>% 
    slice(1) -> tab_2row
  
  incProgress(1.0, detail = 'Generating tab file')
  
  tab_2row[1] <- latitude
  tab_2row[2] <- longitude  
  tab_2row[3] <- ws_clean_name %>% parse_number()
  tab_2row %>% 
    mutate(row = 2) -> tab_2row_fin
  
  t_tab_fin %>% 
    dplyr::select(3,4,5) %>% 
    slice(1) -> tab_3row
  
  tab_3row[[1]] <- count_sectors
  tab_3row[[2]] <- 1
  tab_3row[[3]] <- 0
  tab_3row %>% 
    mutate(row = 3) -> tab_3row_fin
  
  tibble(var_ws_bin  = tab_row1 %>% as.character()) %>% 
    mutate(row = 1) %>% 
    full_join(tab_2row_fin) %>% 
    full_join(tab_3row_fin) %>% 
    dplyr::select(-row) %>% 
    full_join(t_tab_fin) -> tab_ws_wd_file
  })
}

generate_alpha_break <- function(min, max) {
  max - min -> range
  
  if (range < 0.01) {
    brk = 0.003
  } else if (range < 0.02) {
    brk = 0.004
  } else if (range < 0.05) {
    brk = 0.007
  } else if (range < 0.10) {
    brk = 0.03
  } else if (range < 0.20) {
    brk = 0.04
  } else if (range < 0.50) {
    brk = 0.07
  } else if (range < 0.75) {
    brk = 0.09
  } else if (range < 1) {
    brk = 0.13
  } else if (range < 2) {
    brk = 0.23
  } else if (range < 5) {
    brk = 0.53
  } else {
    brk = 1
  }
  
  if (min > 0) {
    mylist <- list(c(0, max %>% plyr::round_any(brk, ceiling)), seq(0, max %>% plyr::round_any(brk, ceiling), brk))
  } else {
    mylist <- list(c(min %>% plyr::round_any(brk, floor), max %>% plyr::round_any(brk, ceiling)), seq(min %>% plyr::round_any(brk, floor), max %>% plyr::round_any(brk, ceiling), brk))
  }
  
  return(mylist)
}

sensor_rename_keep_underscore <- function(sensor_name){
  sensor_name %>% 
    toupper() %>%
    str_replace_all("([0-9]+)_([0-9])", "\\1.\\2") %>% 
    str_replace_all("_M_S", " [m/s]") %>%
    str_replace_all("_U_00B0", " [\u00b0]") %>%
    str_replace_all("_U_FFFD", " [\u00b0]") %>%
    str_replace_all("PERCENT", " [%]") %>% 
    str_replace_all("MBAR", " [mbar]") %>%
    # str_replace_all("_", "") %>%
    str_replace_all("MEAN", "Mean") %>% 
    str_replace_all("MIN", " Min") %>% 
    str_replace_all("SD", " SD") %>% 
    str_replace_all("HPA", " [mbar]") %>%
    str_replace_all("KPA", " [mbar]") %>%
    str_replace_all("]C", "C]") -> new_sensor_name
  return(new_sensor_name)
}


column_sensor_rename1 <- function(sensor_name){
  print("column_sensor_rename1")
  sensor_name %>% 
    toupper() %>%
    str_replace_all("_M_S", "[m/s]") %>%
    str_replace_all("([0-9]+)_([0-9])", ".") %>%
    str_replace_all("SHEARED", "Sheared") %>% 
    str_replace_all("PERCENT", " [%]") %>% 
    str_replace_all("MBAR", " [mbar]") %>%
    str_replace_all("_MEAN", " ") %>% 
    str_replace_all("MIN", " Min") %>% 
    str_replace_all("SD", " SD") %>% 
    str_replace_all("HPA", " [hPa]") %>% 
    str_replace_all("]C", "C]")
}

winddatamean_air_density <- function(data){
  data %>% 
    dplyr::select(-contains("AD")) -> wdat 
  wdat %>% 
    colnames() %>% 
    enframe(value = "sen") %>% 
    mutate(temp = sen %>% str_detect("T_")) %>% 
    mutate(pres = sen %>% str_detect("P_")) %>% 
    mutate(rh = sen %>% str_detect("RH_")) -> tpr_data
  
  
  tpr_data %>%    
    filter(temp == T) %>% 
    dplyr::select(2) %>% 
    mutate(ht = sen %>% parse_number()) -> temp_ht
  
  
  tpr_data %>%
    filter(pres == T) %>% 
    dplyr::select(2) %>% 
    mutate(ht = sen %>% parse_number()) -> pres_ht
  
  
  
  tpr_data %>%
    filter(rh == T) %>% 
    dplyr::select(2) %>% 
    mutate(ht = sen %>% parse_number()) -> rh_ht 
  
  if(nrow(temp_ht) & nrow(pres_ht) & nrow(rh_ht) != 0){
    print("temp, pres and rh available")
    
    get_nearest_psen <- function(x){
      
      pres_ht %>% 
        mutate(htsen = x) %>% 
        mutate(dif = abs(ht - htsen)) %>% 
        arrange(dif) %>% 
        slice(1) %>% 
        pull(sen)
      
    }
    
    get_nearest_rhsen <- function(x){
      
      rh_ht %>% 
        mutate(htsen = x) %>% 
        mutate(dif = abs(ht - htsen)) %>% 
        arrange(dif) %>% 
        slice(1) %>% 
        pull(sen)
      
    }
    
    
    temp_ht %>% 
      mutate(pres = ht %>% map(get_nearest_psen) %>% unlist()) %>% 
      mutate(rh = ht %>% map(get_nearest_rhsen) %>% unlist())-> tprh_comb
    
    ad_gen_func <- function(i, comb, data){
      comb %>% 
        slice(i) -> trp_list
      
      data %>%
        mutate_at(vars(-1), ~ifelse(. == 9999, NA, .)) -> data
      
      data %>% 
        dplyr::select(`Date/Time`, trp_list$sen, trp_list$pres, trp_list$rh) %>% 
        mutate(month = `Date/Time` %>% lubridate::month(label = T)) %>% 
        mutate(hour = `Date/Time` %>% lubridate::hour()) %>% 
        rename("t" = trp_list$sen,
               "p" = trp_list$pres,
               "r" = trp_list$rh) -> trp_1
      
      trp_1 %>% 
        pivot_longer(c("t", "p", "r")) %>% 
        group_by(month,hour, name) %>% 
        summarise(mean = value %>% mean(na.rm =T)) %>% 
        ungroup() -> trp_lookup
      # pivot_wider(names_from = "month", values_from = "mean") %>% 
      # arrange(name, hour) %>% View()
      
      
      trp_lookup %>% 
        filter(name == "t") %>% 
        dplyr::select(-name) %>% 
        rename("tlookup" = "mean") -> tlookup
      
      tlookup %>% 
        group_by(month) %>% 
        summarise(tlookup_m = tlookup %>% mean(na.rm = T)) -> tlookup_m
      
      tlookup %>% 
        group_by(hour) %>% 
        summarise(tlookup_h = tlookup %>% mean(na.rm = T)) -> tlookup_h
      
      trp_lookup %>% 
        filter(name == "p") %>% 
        dplyr::select(-name) %>% 
        rename("plookup" = "mean") -> plookup
      
      plookup %>% 
        group_by(month) %>% 
        summarise(plookup_m = plookup %>% mean(na.rm = T)) -> plookup_m
      
      plookup %>% 
        group_by(hour) %>% 
        summarise(plookup_h = plookup %>% mean(na.rm = T)) -> plookup_h
      
      trp_lookup %>% 
        filter(name == "r") %>% 
        dplyr::select(-name) %>% 
        rename("rlookup" = "mean") -> rlookup
      
      rlookup %>% 
        group_by(month) %>% 
        summarise(rlookup_m = rlookup %>% mean(na.rm = T)) -> rlookup_m
      
      rlookup %>% 
        group_by(hour) %>% 
        summarise(rlookup_h = rlookup %>% mean(na.rm = T)) -> rlookup_h
      
      rlookup %>% 
        summarise(rlookup_m = rlookup %>% mean(na.rm = T))%>% pull() -> rlookup_whole
      
      tlookup %>% 
        summarise(tlookup_whole = tlookup %>% mean(na.rm = T))%>% pull() -> tlookup_whole
      
      plookup %>% 
        summarise(plookup_m = plookup %>% mean(na.rm = T)) %>% pull() -> plookup_whole  
      
      trp_1 %>% 
        left_join(tlookup, by = c("month", "hour")) %>% 
        left_join(plookup, by = c("month", "hour")) %>% 
        left_join(rlookup, by = c("month", "hour")) %>% 
        left_join(tlookup_m, by = c("month")) %>% 
        left_join(plookup_m, by = c("month")) %>% 
        left_join(rlookup_m, by = c("month")) %>% 
        left_join(tlookup_h, by = c("hour")) %>% 
        left_join(plookup_h, by = c("hour")) %>% 
        left_join(rlookup_h, by = c("hour")) %>% 
        mutate(tlookup_whole = tlookup_whole) %>% 
        mutate(plookup_whole = plookup_whole) %>% 
        mutate(rlookup_whole = rlookup_whole) %>%
        mutate(t = ifelse(is.na(t), tlookup, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup, p)) %>% 
        mutate(r = ifelse(is.na(r), rlookup, r)) %>% 
        mutate(t = ifelse(is.na(t), tlookup_m, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup_m, p)) %>% 
        mutate(r = ifelse(is.na(r), rlookup_m, r)) %>% 
        mutate(t = ifelse(is.na(t), tlookup_h, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup_h, p)) %>% 
        mutate(r = ifelse(is.na(r), rlookup_h, r)) %>% 
        mutate(t = ifelse(is.na(t), tlookup_whole, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup_whole, p)) %>% 
        mutate(r = ifelse(is.na(r), rlookup_whole, r)) -> trp_cal_data
      
      paste0("AD_", parse_number(trp_list$sen),"_mean", " [kg/m3]") -> adcolname
      
      
      trp_cal_data %>% 
        dplyr::select(`Date/Time`, t, p, r) %>%
        mutate(pr_in_kpa = p/10) %>%
        mutate(tem_in_kel= t+273.15) %>%
        mutate(rh_sen_by_100 = r/100) %>%
        mutate(psat=(2.05*10^-8)*exp(0.0631846*tem_in_kel)) %>%
        mutate({{adcolname}} := (1/tem_in_kel*((pr_in_kpa/0.287)-(rh_sen_by_100*psat*(1/0.287-1/0.461))))) %>% 
        dplyr::select(adcolname) %>% round(3) -> newad_col
      
    }
    
    1:nrow(tprh_comb) %>% 
      map_dfc(ad_gen_func, tprh_comb, wdat) -> ad_cols_generated
    
    wdat %>% 
      bind_cols(ad_cols_generated) -> wdat_with_ad
    var <- "AD is calculated from T, P and Rh sensors present in timeseries file."
    return(list(wdat_with_ad, var))
  } else if(nrow(temp_ht) & nrow(pres_ht) !=0 & nrow(rh_ht) == 0){
    
    
    
    rh_ht <- tibble(pres_ht)
    rh_ht$sen <- str_replace_all(rh_ht$sen, "^p", "rh")
    rh_ht$sen <- str_replace_all(rh_ht$sen, "mbar", "percent")
    
    print("temp and pres available")
    
    get_nearest_psen <- function(x){
      
      pres_ht %>% 
        mutate(htsen = x) %>% 
        mutate(dif = abs(ht - htsen)) %>% 
        arrange(dif) %>% 
        slice(1) %>% 
        pull(sen)
      
    }
    
    get_nearest_rhsen <- function(x){
      
      rh_ht %>% 
        mutate(htsen = x) %>% 
        mutate(dif = abs(ht - htsen)) %>% 
        arrange(dif) %>% 
        slice(1) %>% 
        pull(sen)
      
    }
    
    
    temp_ht %>% 
      mutate(pres = ht %>% map(get_nearest_psen) %>% unlist()) %>% 
      mutate(rh = ht %>% map(get_nearest_rhsen) %>% unlist()) %>%
      dplyr::select(-2) -> tprh_comb
    
    ad_gen_func <- function(i, comb, data){
      
      comb %>% 
        slice(i) -> trp_list
      data %>%
        mutate_at(vars(-1), ~ifelse(. == 9999, NA, .)) -> data
      
      data %>% 
        dplyr::select(`Date/Time`, trp_list$sen, trp_list$pres) %>% 
        mutate(month = `Date/Time` %>% lubridate::month(label = T)) %>% 
        mutate(hour = `Date/Time` %>% lubridate::hour()) %>% 
        rename("t" = trp_list$sen,
               "p" = trp_list$pres) -> trp_1
      
      trp_1 %>% 
        pivot_longer(c("t", "p")) %>% 
        group_by(month,hour, name) %>% 
        summarise(mean = value %>% mean(na.rm =T)) %>% 
        ungroup() -> trp_lookup
      # pivot_wider(names_from = "month", values_from = "mean") %>% 
      # arrange(name, hour) %>% View()
      
      
      trp_lookup %>% 
        filter(name == "t") %>% 
        dplyr::select(-name) %>% 
        rename("tlookup" = "mean") -> tlookup
      
      tlookup %>% 
        group_by(month) %>% 
        summarise(tlookup_m = tlookup %>% mean(na.rm = T)) -> tlookup_m
      
      tlookup %>% 
        group_by(hour) %>% 
        summarise(tlookup_h = tlookup %>% mean(na.rm = T)) -> tlookup_h
      
      trp_lookup %>% 
        filter(name == "p") %>% 
        dplyr::select(-name) %>% 
        rename("plookup" = "mean") -> plookup
      
      plookup %>% 
        group_by(month) %>% 
        summarise(plookup_m = plookup %>% mean(na.rm = T)) -> plookup_m
      
      plookup %>% 
        group_by(hour) %>% 
        summarise(plookup_h = plookup %>% mean(na.rm = T)) -> plookup_h
      
      trp_lookup %>% 
        filter(name == "r") %>% 
        dplyr::select(-name) %>% 
        rename("rlookup" = "mean") -> rlookup
      
      # rlookup %>% 
      #   group_by(month) %>% 
      #   summarise(rlookup_m = rlookup %>% mean(na.rm = T)) -> rlookup_m
      # 
      
      tlookup %>% 
        summarise(tlookup_whole = tlookup %>% mean(na.rm = T))%>% pull() -> tlookup_whole
      
      plookup %>% 
        summarise(plookup_m = plookup %>% mean(na.rm = T)) %>% pull() -> plookup_whole
      
      trp_1 %>% 
        left_join(tlookup, by = c("month", "hour")) %>% 
        left_join(plookup, by = c("month", "hour")) %>% 
        # left_join(rlookup, by = c("month", "hour")) %>% 
        left_join(tlookup_m, by = c("month")) %>% 
        left_join(plookup_m, by = c("month")) %>% 
        # left_join(rlookup_m, by = c("month")) %>% 
        mutate(tlookup_whole=tlookup_whole) %>% 
        mutate(plookup_whole=plookup_whole) %>%
        mutate(t = ifelse(is.na(t), tlookup, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup, p)) %>% 
        #mutate(r = ifelse(is.na(r), rlookup, r)) %>% 
        mutate(t = ifelse(is.na(t), tlookup_m, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup_m, p)) %>%  
        mutate(t = ifelse(is.na(t), tlookup_h, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup_h, p)) %>% 
        # mutate(r = ifelse(is.na(r), rlookup_h, r)) %>%
        mutate(t = ifelse(is.na(t), tlookup_whole, t)) %>%  
        mutate(p = ifelse(is.na(p), plookup_whole, p)) -> trp_cal_data
      #mutate(r = ifelse(is.na(r), rlookup_m, r)) 
      
      paste0("AD_", parse_number(trp_list$sen),"_mean", " [km/m3]") -> adcolname
      
      r<-0
      trp_cal_data %>% 
        dplyr::select(`Date/Time`, t, p, r) %>% 
        mutate(pr_in_kpa =p/10) %>%
        mutate(tem_in_kel= t+273.15) %>%
        mutate(rh_sen_by_100 = r/100) %>%
        mutate(psat=(2.05*10^-8)*exp(0.0631846*tem_in_kel)) %>%
        mutate({{adcolname}} := (1/tem_in_kel*((pr_in_kpa/0.287)-(rh_sen_by_100*psat*(1/0.287-1/0.461))))) %>% 
        dplyr::select(adcolname) %>% round(3) -> newad_col
      
    }
    
    1:nrow(tprh_comb) %>% 
      map_dfc(ad_gen_func, tprh_comb, wdat) -> ad_cols_generated
    
    wdat %>% 
      bind_cols(ad_cols_generated) -> wdat_with_ad
   var <- "AD is calculated from temperature and pressure sensors present (Rh sensor not present) in timeseries file."
    return(list(wdat_with_ad, var))
  } else {
    var <- "AD is not calculated as either Temperature or Pressue sensor is missing."
    return(list(data, var))
  }
}
retrive_from_s3_script <- function(obj,name){
  ## Sample object obj <- paste(username,process_id,file_dir,object_file_name,sep='/')
  ## "test-user/1234/meaurement/demo.rds"
  # https://windvista-dev.s3.amazonaws.com/123%40sirpi.io/0123/raw/raw.txt
  #See the
  #aws.s3::get_bucket_df(bucket =Sys.getenv("AWS_S3_BUCKET"))
  found_object_entry <- aws.s3::object_exists(
    object = obj,bucket = Sys.getenv("AWS_S3_BUCKET")
  )
  if(found_object_entry){
    
    aws.s3::save_object(
      object = obj, 
      # file = paste("session",authtoken,obj,sep='/'),
      file = paste0(name),
      bucket =Sys.getenv("AWS_S3_BUCKET")
    )
    return(TRUE)
  }
  else{
    return(FALSE)
  }
  
}
add_col_for_direction <- function(winddata_mean_){
  print("add_col_for_direction")
  
  winddata_mean_ %>%
    select(contains(c("WD","wd"))) -> wind_col_data 
  
  if(ncol(wind_col_data) != 0){
    colnames(wind_col_data) %>%
      str_sort(numeric = TRUE, decreasing = TRUE) ->sorted_column_name 
    
    setcolorder(wind_col_data, c(sorted_column_name)) -> ordered_wd_df 
    max.col(!is.na(ordered_wd_df[1:length(sorted_column_name)]), "first") -> index 
    
    unlist(lapply(1:length(index), function(x) ordered_wd_df[x, index[x]])) -> wd  
    winddata_mean_ %>% select(c(date_time,all_of(contains("WS")))) -> final_result 
    cbind(final_result, wd) -> final_result 
  } else {
    winddata_mean_
  }
  
}
add_all_cols_for_direction <- function(winddata_mean_){
  print("add_all_cols_for_direction")
  winddata_mean_ %>% colnames()->oldnames
  winddata_mean_ %>% colnames() %>% str_replace_all("_u_fffd", "")->newnames
  winddata_mean_ %>% 
    data.table::setnames(oldnames, newnames) -> final_result
}
get_combinations <- function(infile, comb){
  infile %>%
    raw_txt_read_clean() %>%
    cleaned_data_shear() %>% 
    drop_na(date_time) %>% 
    raw_with_mean() %>% 
    add_col_for_direction() -> df
  df[2:(length(df)-1)] -> df
  df %>%
    colnames()%>%
    get_ws_for_all_ht() -> filesensors
  sort(filesensors %>% parse_number()) -> heightsid
  names(heightsid) <- as.character(0:(length(heightsid)-1))
  
  plyr::ldply(comb$combinations, data.frame, .id = "comb") %>% filter(isSelected) %>%
    mutate(id = (heightsid[as.character(id)])) %>% select(-3) -> comb_data
  
  
  comb_data %>% 
    group_by(comb) %>% 
    summarise(comb = glue_collapse(anemo, sep = ",")) %>% 
    ungroup() %>% 
    mutate(id = 1:n()) %>% 
    dplyr::select(id, comb)
}
stylecolorlimit <- function(x, level = 3){
  print("stylecolorlimit")
  limit = (min(x) -max(x))/5
  c((min(x) - 0.01), (max(x) + 0.01))
}
read_parquet_files_in_folder <- function(folder_path) {
  parquet_data <- list()
  file_names <- list.files(path = folder_path, pattern = "\\.parquet$", full.names = TRUE)
  
  for (file_path in file_names) {
    file_name <- basename(file_path)
    var_name <- gsub("\\.parquet$", "", file_name)
    parquet_data[[var_name]] <- arrow::read_parquet(file_path)
  }
  
  return(parquet_data)
}


momm_calc <- function(data, sen){
  print("momm_calculation")
  
  data %>% 
    pull(sen) %>% 
    mean(na.rm = T) -> simple_mean
  
  
  tibble(month = month.abb,
         month_size = c(31, 28.24, 31, 30,
                        31, 30, 31, 31,
                        30, 31, 30, 31)) -> month_size_df
  
  data %>% 
    dplyr::select(c(date_time, sen)) %>% 
    rename("ws" = sen) %>% 
    mutate(year = date_time %>% lubridate::year()) %>% 
    mutate(month = date_time %>% lubridate::month(label = T)) %>% 
    group_by(month) %>% 
    summarise(mean = ws %>% mean(na.rm = T),
              vdp = length(which(!is.na(ws))), .groups = 'drop') %>% 
    ungroup() %>% 
    mutate(valid_days = vdp/144) %>% 
    left_join(month_size_df, by = "month") %>% 
    mutate(cf = valid_days/month_size) %>% 
    mutate(cf = ifelse(cf > 1,1,cf)) %>% 
    mutate(month_size_cf = month_size*cf) %>% 
    mutate(monthsize_x_mean = month_size * mean) %>% 
    mutate(monthsize_x_cf_mean = month_size * mean * cf) -> tab_alldata
  
  tab_alldata %>% 
    pull(month_size) %>% 
    sum(na.rm = T) -> total_month_size
  
  tab_alldata %>% 
    pull(month_size_cf) %>% 
    sum(na.rm = T) -> total_month_size_cf
  
  tab_alldata %>% 
    pull(monthsize_x_mean) %>% 
    sum(na.rm = T) -> total_monthsize_x_mean
  
  
  tab_alldata %>% 
    pull(monthsize_x_cf_mean) %>% 
    sum(na.rm = T) -> total_monthsize_x_cf_mean
  
  
  total_monthsize_x_cf_mean/total_month_size_cf -> momm_with_cf
  
  round(momm_with_cf, 3)
  
}


