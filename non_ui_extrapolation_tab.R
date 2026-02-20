
# get_extrapolation_data <- function(input.select_height, input.drop_na_check, all_combinations_list,
#                                    input.alpha, input.z0, session.token, client_mast_name_rec,
#                                    input.bin_frequency_bymonth, input.bin_frequency_timestamp,
#                                    input.bin_frequency_byhour, input.bin3, configutation_selected,
#                                    input.summary_ht,system_summary_data_excel){
#   
#   source("wind_functions.R", local = T)
#   
#   all_comb_extrapolation_temp <- tibble()
#   constant_report <- tibble()
#   bymonth_report <- tibble()
#   byhour_report <- tibble()
#   powerlawtable_report <- tibble()
#   bymonth_hour_report <- tibble()
#   systems_name <- client_mast_name_rec
#   wb1 <- createWorkbook()
#   
#   for (i_comb in 1:length(all_combinations_list)) {
#     print(paste0("====================================================i_comb ==== ", all_combinations_list[i_comb]))
#     # print("########## read parquet files ############################################## ") 
#     {
#       combination_ex <- all_combinations_list[i_comb]
#       
#       folder_path <- paste0(session.token, '/', combination_ex)
#       if (!dir.exists(folder_path)) {
#         
#         if (input.drop_na_check) {
#           folder_path <- paste0(session.token,'/without_na/', combination_ex)
#         } else {
#           folder_path <- paste0(session.token, '/with_na/', combination_ex)
#         }
#       }
#       data_from_cron_all_comb <- read_parquet_files_in_folder(folder_path)
#     }
#     
#     # common reactives across methods =================
#     new_heights_fun <- function(){
#       req(input.select_height) %>% as.numeric()
#     }
#     new_heights <- new_heights_fun()
#     
#     hts_for_computation_reactive_comb_fun <- function(){
#       
#       combination_ex %>% 
#         # hts_for_computation_reactive() %>% 
#         str_split(pattern = "_") %>% 
#         unlist()
#       
#     }
#     hts_for_computation_reactive_comb <- hts_for_computation_reactive_comb_fun()
#     
#     windsensor_input_comb_fun <- function(){
#       ##print("windsensor_input")
#       
#       data_from_cron_all_comb$winddata_mean0 %>%
#         colnames() %>%
#         get_ws_for_all_ht() -> filesensors 
#       # choices[1] -> comb_sel
#       comb_sel <- combination_ex
#       
#       comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
#       
#       filesensors %>% 
#         enframe() %>% 
#         mutate(dig = value %>% parse_number() %>% round(4)) %>% 
#         filter(dig %in% hts) %>% 
#         mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
#         filter(l3 == F) %>% 
#         pull(value)
#     }
#     windsensor_input_comb <- windsensor_input_comb_fun()
#     
#     optimal_heights_rec_comb_fun <- function(){
#       
#       ##print("optimal_heights_rec_comb")
#       tibble(input_heights = new_heights,
#              nearest_sensor_heights = new_heights %>%
#                map_dbl(get_nearest_height_val,
#                        req(windsensor_input_comb) %>%
#                          parse_number()),
#              nearest_override_sensor_heights = new_heights %>%
#                map_dbl(get_nearest_height_val,
#                        req(hts_for_computation_reactive_comb) %>% as.numeric())) -> df 
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         dplyr::select(starts_with("ws")) %>% 
#         colnames() %>% 
#         get_ws_for_all_ht() %>% 
#         enframe() %>% 
#         rename(nearest_override_sensor_heights_colname = value) %>%
#         mutate(nearest_sensor_heights = nearest_override_sensor_heights_colname %>% parse_number()) %>%
#         group_by(nearest_sensor_heights) %>% 
#         mutate(count = n()) %>% 
#         mutate(l1 = (count == 1)) %>% 
#         mutate(l2 =  nearest_override_sensor_heights_colname %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_syn_|_ne_|_sd_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")) %>% 
#         filter(l1 == T | l2 == F) %>% 
#         ungroup() %>% 
#         mutate(l3 = nearest_override_sensor_heights_colname %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
#         filter(l3 == F) %>% 
#         filter(nearest_sensor_heights %in% df$nearest_sensor_heights) %>% 
#         dplyr::select("nearest_sensor_heights","nearest_override_sensor_heights_colname") -> new_col_df
#       
#       left_join(df,new_col_df,by = "nearest_sensor_heights") ->ohr
#     }
#     optimal_heights_rec_comb <- optimal_heights_rec_comb_fun()
#     
#     max_height_sensor_name_optimal_table_rec_fun <- function(){
#       print("max_height_sensor_name_optimal_table_rec")
#       optimal_heights_rec_comb %>% 
#         pull(nearest_override_sensor_heights) %>%
#         max() -> max_height_optimal_table
#       
#       optimal_heights_rec_comb  %>%  
#         filter(nearest_override_sensor_heights == max_height_optimal_table) %>% 
#         slice(1) %>% 
#         pull(nearest_override_sensor_heights_colname) 
#     }
#     max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_fun()
#     
#     ###### Constant tab #################################################
#     
#     
#     # constant reactives =======================
#     constant_alpha_z0_comb_fun <- function(){
#       #print("constant_alpha_z0")
#       # input.alpha <- req(input$alpha) %>% as.numeric()
#       # input.z0 <- req(input$z0) %>% as.numeric()
#       
#       data_from_cron_all_comb$constant_alpha_from_cron %>% 
#         mutate(
#           constant_alpha_pl_capped = case_when(
#             constant_alpha_pl < input.alpha[1] ~ input.alpha[1],
#             constant_alpha_pl > input.alpha[2] ~ input.alpha[2],
#             TRUE ~ constant_alpha_pl
#           ),
#           constant_z0_ll_capped = case_when(
#             constant_z0_ll < input.z0[1] ~ input.z0[1],
#             constant_z0_ll > input.z0[2] ~ input.z0[2],
#             TRUE ~ constant_z0_ll
#           ),
#           time_window_id = row_number()
#         )
#     }
#     constant_alpha_z0_comb <- constant_alpha_z0_comb_fun()
#     
#     constant_winddata_mean_az_comb_fun <- function(){
#       #print("constant_winddata_mean_az")
#       data_from_cron_all_comb$winddata_mean_constant %>% 
#         left_join(constant_alpha_z0_comb_fun(), 
#                   by = "time_window_id")
#     }
#     constant_winddata_mean_az_comb <- constant_winddata_mean_az_comb_fun()
#     
#     winddata_mean_download_tsv_2_comb_fun <- function(){
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       windsensor_input_comb -> windsensor_input_comb_super
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(windsensor_input_comb),contains("wd"))) %>%
#           arrange(date_time) %>%
#           mutate(time_window_id = row_number()) %>%
#           rename("WD" = all_of(starts_with("wd"))) -> wsmean
#       } else {
#         tibble() -> wsmean
#       }
#       wsmean
#       
#     }
#     winddata_mean_download_tsv_2_comb <- winddata_mean_download_tsv_2_comb_fun()
#     
#     constant_winddata_mean_az_comb_fun <- function(){
#       #print("constant_winddata_mean_az")
#       data_from_cron_all_comb$winddata_mean_constant %>% 
#         left_join(constant_alpha_z0_comb_fun(), 
#                   by = "time_window_id")
#     }
#     constant_winddata_mean_az_comb <- constant_winddata_mean_az_comb_fun()
#     
#     constant_predicted_power_law_comb_fun <- function(){
#       #print('constant_predicted_power_law')
#       new_heights %>% 
#         map_dfc(predict_constant_ws, 
#                 data_from_cron_all_comb$winddata_mean0,
#                 constant_winddata_mean_az_comb_fun()$constant_alpha_pl, 
#                 optimal_heights_rec_comb) -> ts_constant_alpha 
#       
#       
#       ts_constant_alpha %>% 
#         summarise_all(mean, na.rm = T) %>% 
#         mutate(time_window_id = row_number()) -> alpha
#       
#     }
#     constant_predicted_power_law_comb<-constant_predicted_power_law_comb_fun()
#     
#     constant_predicted_log_law_comb_fun <- function(){
#       #print("constant_predicted_log_law")
#       
#       new_heights %>% 
#         map_dfc(predict_constant_ws_log_law, 
#                 data_from_cron_all_comb$winddata_mean0,
#                 constant_winddata_mean_az_comb_fun()$constant_z0_ll, 
#                 optimal_heights_rec_comb) -> ts_constant_z0
#       
#       
#       ts_constant_z0 %>% 
#         summarise_all(mean, na.rm = T) %>% 
#         mutate(time_window_id = row_number())
#     }
#     constant_predicted_log_law_comb<-constant_predicted_log_law_comb_fun()
#     
#     constant_master_comb_fun <- function(){
#       #print("constant_master")
#       constant_winddata_mean_az_comb_fun() %>% 
#         left_join(left_join(constant_predicted_power_law_comb_fun(),
#                             constant_predicted_log_law_comb_fun()))
#     }
#     constant_master_comb<-constant_master_comb_fun()
#     
#     value_box_ws_comb_fun <- function(){
#       #print("value_box_ws")
#       constant_master_comb_fun() %>% 
#         create_value_box_ws(new_heights)
#     }
#     value_box_ws_comb<-value_box_ws_comb_fun()
#     
#     const_momm_comb_fun <- function(){
#       
#       #print("const_momm reactive")
#       
#       # list(new_heights,
#       #      optimal_heights_rec(),
#       #      input$summary_ht,
#       #      constant_winddata_mean_az(),
#       #      winddata_mean_download_tsv_2_comb()) -> const_list_super
#       
#       constant_winddata_mean_az_comb_fun() %>%
#         select(c(ts,constant_alpha_pl,time_window_id)) -> constantz
#       
#       winddata_mean_download_tsv_2_comb_fun() %>%
#         select(-contains("WD")) %>%
#         mutate(time_window_id= row_number())  -> timeseries_constant
#       
#       timeseries_constant %>%
#         mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
#         mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
#       
#       new_heights %>%
#         as.numeric() %>%
#         map_dfc(add_col_to_df,
#                 timeseries_constant_all,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "constant_alpha_pl") %>%
#         mutate(time_window_id = row_number()) -> predicted_windspeed_constant
#       
#       timeseries_constant_all %>%
#         left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
#       
#       # data_for_momm_constant %>%
#       #   select(contains(paste0("ws_pl_",new_heights,"_m_s"))) %>%
#       #   pull() %>%
#       #   mean(na.rm = T) -> simple_mean_constant
#       
#       # data_for_momm_ts 
#       
#       
#       vector_momm_pl<-c()
#       new_heights->target_heights
#       
#       for(i in 1:length(target_heights)){
#         
#         target_heights[i] %>%
#           as.numeric() %>%
#           map_dfc(add_col_to_df,
#                   timeseries_constant_all,
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                     parse_number(),
#                   "constant_alpha_pl") %>%
#           mutate(time_window_id = row_number()) -> predicted_windspeed_constant
#         
#         timeseries_constant_all %>%
#           left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
#         
#         get_tab_alldata_power_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
#         get_method_momm(tab_alldata) -> constant_momm 
#         vector_momm_pl <- c(vector_momm_pl, constant_momm)
#       }
#       constant_momm_tibble_pl = tibble("Law" = "power",
#                                        "Height [M]" = new_heights,
#                                        "MoMM [m/s]" = vector_momm_pl)
#       
#       
#       constant_winddata_mean_az_comb_fun() %>%
#         select(c(ts,constant_z0_ll,time_window_id)) -> constantz
#       
#       winddata_mean_download_tsv_2_comb_fun() %>%
#         select(-contains("WD")) %>%
#         mutate(time_window_id= row_number())  -> timeseries_constant
#       
#       timeseries_constant %>%
#         mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
#         mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
#       
#       
#       # data_for_momm_constant %>%
#       #   select(contains(paste0("ws_ll_",req(new_heights) ,"_m_s"))) %>%
#       #   pull() %>%
#       #   mean(na.rm = T) -> simple_mean_constant
#       
#       #get_tab_alldata_log_law(data_for_momm_constant, new_heights) -> tab_alldata_constant
#       # constant_momm_vector_ll = c()
#       vector_momm_ll <- c()
#       new_heights->target_heights
#       for(i in 1:length(target_heights)){
#         target_heights[i] %>%
#           as.numeric() %>%
#           map_dfc(add_col_to_df_log_law,
#                   timeseries_constant_all,
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                     parse_number(),
#                   "constant_z0_ll") %>%
#           mutate(time_window_id = row_number()) -> predicted_windspeed_constant
#         timeseries_constant_all %>%
#           left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
#         get_tab_alldata_log_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
#         get_method_momm(tab_alldata) -> constant_momm 
#         vector_momm_ll <- c(vector_momm_ll, constant_momm)
#       }
#       
#       constant_momm_tibble_ll = tibble("Law" = "log",
#                                        "Height [M]" = new_heights,
#                                        "MoMM [m/s]" = vector_momm_ll)
#       
#       rbind(constant_momm_tibble_pl, constant_momm_tibble_ll) ->const_tibble
#       
#       value_box_ws_comb_fun() -> df1 
#       
#       
#       df1 %>% 
#         rename(`Height [M]` = `Height [m]`)-> df1
#       df1 %>% 
#         left_join(const_tibble, by = c("Law","Height [M]"))->df1
#       
#       
#     }
#     const_momm_comb<-const_momm_comb_fun()
#     
#     
#     # all reactives required for downlading plots and tables ->> numbers and stuff 
#     # simulta saving plot in session 
#     
#     #variable used 
#     client_mast_name_rec
#     
#     # constant plot download reactives ===========
#     winddata_mean_fun <- function(){
#       
#       print("winddata_mean start")
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(req(windsensor_input_comb))){
#         
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(req(windsensor_input_comb)),contains("wd"))) -> df
#         
#         
#         if(input.drop_na_check == T){
#           df %>% 
#             drop_na(-c(contains("wd"))) -> df
#         } 
#         
#         
#         df %>%
#           arrange(date_time) %>%
#           mutate(time_window_id = row_number()) %>%
#           rename("WD" = all_of(starts_with("wd"))) -> wsmean
#       } else {
#         tibble() -> wsmean
#       }
#       print("winddata_mean end")
#       wsmean
#       
#     }
#     winddata_mean <- winddata_mean_fun()
#     
#     constant_predicted_power_law_constant_plot_fun <- function(){
#       print('constant_predicted_power_law_constant_plot')
#       
#       constant_winddata_mean_az_comb %>%
#         select(c(ts,constant_alpha_pl,time_window_id)) -> constantz 
#       
#       winddata_mean %>%
#         select(-contains("WD")) %>%
#         mutate(time_window_id= row_number())  -> timeseries_constant 
#       
#       timeseries_constant %>%
#         mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
#         mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all 
#       
#       new_heights %>%
#         as.numeric() %>%
#         map_dfc(add_col_to_df,
#                 timeseries_constant_all,
#                 new_heights %>% as.numeric() %>%
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% as.numeric() %>%
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>%
#                   parse_number(),
#                 "constant_alpha_pl") %>%
#         mutate(time_window_id = row_number()) -> predicted_windspeed_constant1 
#       
#       timeseries_constant_all %>%
#         left_join(predicted_windspeed_constant1, 
#                   by="time_window_id")%>%
#         select(c(date_time,
#                  contains(paste0("ws_pl_",new_heights,"_m_s")))) -> data_for_momm_constant 
#       
#       data_for_momm_constant %>% 
#         dplyr::select(-1) %>%
#         colnames() -> wscolsnames
#       
#       wscolsnames %>%
#         map_dfc(momm_calculation, data_for_momm_constant) %>%
#         mutate(ts = 1) %>%
#         mutate(time_window_id = 1) -> constant_momm 
#       
#     }
#     constant_predicted_power_law_constant_plot <- constant_predicted_power_law_constant_plot_fun()
#     
#     constant_predicted_log_law_constant_plot_fun <- function(){
#       
#       constant_winddata_mean_az_comb %>%
#         select(c(ts,constant_z0_ll,time_window_id)) -> constantz 
#       
#       winddata_mean %>%
#         select(-contains("WD")) %>%
#         mutate(time_window_id= row_number())  -> timeseries_constant 
#       
#       timeseries_constant %>%
#         mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
#         mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all 
#       
#       new_heights %>%
#         as.numeric() %>%
#         map_dfc(add_col_to_df_log_law,
#                 timeseries_constant_all,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "constant_z0_ll") %>%
#         mutate(time_window_id = row_number()) -> predicted_windspeed_constant 
#       
#       timeseries_constant_all %>%
#         left_join(predicted_windspeed_constant, by="time_window_id") %>% 
#         select(c(date_time,
#                  contains(paste0("ws_ll_",new_heights,"_m_s"))))-> data_for_momm_constant 
#       
#       data_for_momm_constant %>% 
#         dplyr::select(-1) %>%
#         colnames() -> wscolsnames 
#       
#       wscolsnames %>%
#         map_dfc(momm_calculation, data_for_momm_constant) %>%
#         mutate(time_window_id = 1) -> constant_momm_ll 
#       
#       
#     }
#     constant_predicted_log_law_constant_plot <- constant_predicted_log_law_constant_plot_fun()
#     
#     constant_predicted_power_law_transposed_fun <- function(){
#       print("constant_predicted_power_law_transposed")
#       constant_predicted_power_law_constant_plot %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     constant_predicted_power_law_transposed <- constant_predicted_power_law_transposed_fun()
#     
#     constant_predicted_log_law_transposed_fun <- function(){
#       print("constant_predicted_log_law_transposed")
#       constant_predicted_log_law_constant_plot %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     constant_predicted_log_law_transposed <- constant_predicted_log_law_transposed_fun()
#     
#     constant_predicted_transposed_fun <- function(){
#       print("constant_predicted_transposed")
#       constant_predicted_power_law_transposed %>% 
#         left_join(constant_predicted_log_law_transposed, 
#                   by = "height") %>% 
#         select(height,predicted_wind_speeds_pl,
#                predicted_wind_speeds_ll) %>% 
#         pivot_longer(-height,names_to = "law",
#                      values_to = "ws") %>% 
#         mutate(law = law %>% 
#                  factor() %>% 
#                  fct_recode("Power Law" = "predicted_wind_speeds_pl",
#                             "Log Law" = "predicted_wind_speeds_ll"))
#     }
#     constant_predicted_transposed <- constant_predicted_transposed_fun()
#     
#     heights_rec_fun <- function(){
#       print("heights_rec")
#       seq(0,260,by = 1)
#     }
#     heights_rec <- heights_rec_fun()
#     
#     constant_predicted_power_law_ml_fun <- function(){
#       
#       print("constant_predicted_power_law_ml")
#       
#       heights_rec  %>%
#         map_dfc(add_col_to_df, 
#                 constant_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "constant_alpha_pl_capped") %>% 
#         mutate(time_window_id = row_number()) -> my_data2 
#       return(my_data2)
#     }
#     constant_predicted_power_law_ml <- constant_predicted_power_law_ml_fun()
#     
#     constant_predicted_log_law_ml_fun <- function(){
#       print("constant_predicted_log_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 constant_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "constant_z0_ll_capped") %>% 
#         mutate(time_window_id = row_number())
#     }
#     constant_predicted_log_law_ml <- constant_predicted_log_law_ml_fun()
#     
#     constant_predicted_power_law_transposed_ml_fun <- function(){
#       print("constant_predicted_power_law_transposed_ml")
#       constant_predicted_power_law_ml %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     constant_predicted_power_law_transposed_ml <- constant_predicted_power_law_transposed_ml_fun()
#     
#     constant_predicted_log_law_transposed_ml_fun <- function(){
#       print("constant_predicted_log_law_transposed_ml")
#       constant_predicted_log_law_ml %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% parse_number())
#     }
#     constant_predicted_log_law_transposed_ml <- constant_predicted_log_law_transposed_ml_fun()
#     
#     constant_predicted_transposed_ml_fun <- function(){
#       print("constant_predicted_transposed_ml")
#       constant_predicted_power_law_transposed_ml %>% 
#         left_join(constant_predicted_log_law_transposed_ml, 
#                   by = "height") %>% 
#         select(height,predicted_wind_speeds_pl,
#                predicted_wind_speeds_ll) %>% 
#         pivot_longer(-height,names_to = "law",
#                      values_to = "ws") %>% 
#         mutate(law = law %>% factor() %>% 
#                  fct_recode("Power Law" = "predicted_wind_speeds_pl",
#                             "Log Law" = "predicted_wind_speeds_ll"))
#     }
#     constant_predicted_transposed_ml <- constant_predicted_transposed_ml_fun()
#     
#     value_box_alpha_z0_fun <- function(){
#       print("value_box_alpha_z0")
#       constant_master_comb %>% 
#         create_value_box_alpha_z0()
#       
#     }
#     value_box_alpha_z0 <- value_box_alpha_z0_fun()
#     
#     ws_constant_fun <- function(){
#       print("ws_constant")
#       
#       data_from_cron_all_comb$winddata_mean_constant %>% 
#         pivot_longer(-c(ts,time_window_id), 
#                      names_to = "sensor", 
#                      values_to = "ws") %>% 
#         separate(sensor, 
#                  into = c("c1","ht","stat","m","s"), 
#                  sep = "_", 
#                  convert = TRUE) %>%
#         dplyr::select(-c(c1,stat,m,s)) %>% 
#         mutate(x = log(ht),
#                yp = log(ws))
#     }
#     ws_constant <- ws_constant_fun()
#     
#     constant_plot_fun <- function(){
#       
#       print("constant_plot_download")
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }
#       
#       ws_constant %>% 
#         create_constant_plot(constant_predicted_transposed,
#                              constant_predicted_transposed_ml,
#                              heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),new_height,client_mast_name_rec,"Constant Plot", value_box_alpha_z0)
#       
#     }
#     constant_plot <- constant_plot_fun()
#     
#     
#     
#     
#     
#     
#     
#     add_theme_plot <- theme(panel.background = element_rect(fill = "white",
#                                                             color = "white",
#                                                             size = 1),
#                             plot.background = element_rect(fill = "white",
#                                                            color = "white",
#                                                            size = 1),
#                             panel.grid.major = element_line(color = "#F1F1F1", size = 0.3),
#                             panel.grid.minor = element_line(color = "#F1F1F1", size = 0.05),
#                             plot.title = element_text(face = "bold", size = 33),
#                             plot.subtitle = element_text(face = "bold", size = 20),
#                             axis.title = element_text(face = "bold", size = 25),
#                             axis.text = element_text(face = "bold", size = 20),
#                             legend.text = element_text(face = "bold", size = 20),
#                             legend.title = element_text(face = "bold", size = 25),
#                             legend.position = "right" ,  legend.key.size = unit(1, "cm"),
#                             legend.key.width = unit(1, "cm"),
#                             legend.key.height = unit(0.8, "cm"),
#                             axis.ticks = element_blank())
#     
#     
#     print("report_plots_table_download_constant")
#     
#     tryCatch({
#       dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Constant/",all_combinations_list[i_comb]))
#       print("report_plots_table_download_constant=============================")
#       constant_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Constant/",all_combinations_list[i_comb],"/Constant-Shear-Profile-Plot.png")
#       ggsave(constant_plot_location,plot = constant_plot + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(constant_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(constant_plot_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       constant_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Constant/",all_combinations_list[i_comb],"/Constant-Shear-Profile-Plot.png")
#       ggsave(constant_plot_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     
#     print("report_plots_table_download_constant end")
#     
#     # constant table report reactive ==========
#     
#     ################################################## Timestamp reactives ################################
#     
#     ts_alpha_z0_comb_fun <- function(){
#       #print("ts_alpha_z0")  
#       # input.alpha <- req(input$alpha) %>% as.numeric()
#       # input.z0 <- req(input$z0) %>% as.numeric()
#       data_from_cron_all_comb$ts_alpha_z0_cron %>% 
#         mutate(
#           ts_alpha_pl_capped = case_when(
#             ts_alpha_pl < input.alpha[1] ~ input.alpha[1],
#             ts_alpha_pl > input.alpha[2] ~ input.alpha[2],
#             TRUE ~ ts_alpha_pl
#           ),
#           ts_z0_ll_capped = case_when(
#             ts_z0_ll < input.z0[1] ~ input.z0[1],
#             ts_z0_ll > input.z0[2] ~ input.z0[2],
#             TRUE ~ ts_z0_ll
#           ),
#           ts_u_star = 0.4 * ts_slope_ll,
#           time_window_id = row_number()
#         ) -> ts_alpha_z0
#       # End ts_alpha_z0 ----
#       #print("time stamp ended =============== ")
#       ts_alpha_z0
#     }
#     ts_alpha_z0_comb<-ts_alpha_z0_comb_fun()
#     
#     winddata_mean_ts_comb_fun <- function(){
#       #print("winddata_mean_ts")
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(windsensor_input_comb),contains("wd"))) %>%
#           arrange(date_time) %>%
#           mutate(time_window_id = row_number()) %>%
#           rename("WD" = all_of(starts_with("wd"))) -> wsmean
#       } else {
#         tibble() -> wsmean
#       }
#       #print("winddata_mean end")
#       wsmean
#       
#     }
#     winddata_mean_ts_comb<-winddata_mean_ts_comb_fun()
#     
#     ts_winddata_mean_az_comb_fun <- function(){
#       #print("ts_winddata_mean_az")
#       
#       winddata_mean_ts_comb %>% 
#         left_join(ts_alpha_z0_comb, by = "date_time") %>% 
#         mutate(ts = n() %>% as.numeric())
#     }
#     ts_winddata_mean_az_comb<-ts_winddata_mean_az_comb_fun()
#     
#     ts_predicted_power_law_comb_fun <- function(){
#       #print("ts_predicted_power_law")
#       new_heights %>% 
#         map_dfc(predict_ts_ws,ts_winddata_mean_az_comb, optimal_heights_rec_comb) %>% 
#         as_tibble() 
#       
#     }
#     ts_predicted_power_law_comb<-ts_predicted_power_law_comb_fun()
#     
#     ts_predicted_log_law_comb_fun <- function(){
#       
#       #print("ts_predicted_log_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 ts_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "ts_z0_ll_capped")
#     }
#     ts_predicted_log_law_comb<-ts_predicted_log_law_comb_fun()
#     
#     ts_master_comb_fun <- function(){
#       #print("ts_master")
#       
#       ts_winddata_mean_az_comb %>% 
#         cbind(ts_predicted_power_law_comb,ts_predicted_log_law_comb ) %>% 
#         mutate(time_window_id = row_number()) 
#     }
#     ts_master_comb<-ts_master_comb_fun()
#     create_summary_ts(ts_master_comb) %>% 
#       mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
#       mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts
#     
#     summary_ts$name %>% 
#       map_dfc(momm_calculation, ts_master_comb) %>% 
#       pivot_longer(tidyselect::everything()) %>% 
#       rename(momm = value) -> mommts
#     
#     
#     summary_ts %>% 
#       left_join(mommts) %>% 
#       mutate(`Height [M]` = name %>% parse_number()) %>% 
#       dplyr::select(-name) %>% 
#       rename(Law = rowname,
#              `MoMM [m/s]` = momm,
#              `Windspeed [m/s]` = mean_ws) %>% 
#       dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_ts_table
#     
#     # timeseries plot download ==========
#     ts_overlay_freq_dist_plot_fun <- function(){
#       print("ts_overlay_freq_dist_plot")
#       system_name <- client_mast_name_rec
#       ts_master_comb %>% 
#         create_ts_overlay_freq_dist_plot(input.bin_frequency_timestamp,
#                                          input.alpha,
#                                          max_height_sensor_name_optimal_table_rec,system_name,"Timestamp Plot")
#     }
#     ts_overlay_freq_dist_plot <- ts_overlay_freq_dist_plot_fun()
#     
#     ts_alpha_static_plot_fun <- function() {
#       alpha_min <- min(input.alpha)
#       alpha_max <- max(input.alpha)
#       
#       # Cap alpha values between -0.3 and 1.3
#       capped_min_alpha <- max(alpha_min, -0.3)
#       capped_max_alpha <- min(alpha_max, 1.3)
#       
#       subtitle_text <- paste0("Alpha capped at ", capped_min_alpha, " to ", capped_max_alpha)
#       
#       ts_master_comb %>%
#         ggplot(aes(x = date_time, y = ts_alpha_pl)) +
#         geom_line() +
#         labs(
#           x = " ",
#           y = "Power Law Shear Alpha",
#           title = client_mast_name_rec,
#           subtitle = subtitle_text
#         ) +
#         scale_x_datetime(date_labels = "%b %Y") +
#         geom_hline(yintercept = c(1.3, -1), colour = c("blue", "red"), linetype = 2)
#     }
#     ts_alpha_static_plot <- ts_alpha_static_plot_fun()
#     
#     dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb]))
#     tryCatch({
#       timestamp_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Histogram-Plot.png")
#       ggsave(timestamp_plot_location,plot = ts_overlay_freq_dist_plot + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(timestamp_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(timestamp_plot_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       timestamp_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Histogram-Plot.png")
#       ggsave(timestamp_plot_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     
#     
#     tryCatch({
#       ts_alpha_static_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Alpha-TimeSeries-Plot.png")
#       ggsave(ts_alpha_static_plot_location,plot = ts_alpha_static_plot + add_theme_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(ts_alpha_static_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(ts_alpha_static_plot_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       ts_alpha_static_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Alpha-TimeSeries-Plot.png")
#       ggsave(ts_alpha_static_plot_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     
#     ##########################By month reactives ############################################
#     bymonth_alpha_z0_comb_fun <- function(){
#       #print("bymonth_alpha_z0_comb")
#       # input.alpha <- req(input$alpha) %>% as.numeric()
#       # input.z0 <- req(input$z0) %>% as.numeric()
#       data_from_cron_all_comb$by_month_from_cron %>%
#         mutate(
#           bymonth_alpha_pl_capped = case_when(
#             bymonth_alpha_pl < input.alpha[1] ~ input.alpha[1],
#             bymonth_alpha_pl > input.alpha[2] ~ input.alpha[2],
#             TRUE ~ bymonth_alpha_pl
#           ),
#           bymonth_z0_ll_capped = case_when(
#             bymonth_z0_ll < input.z0[1] ~ input.z0[1],
#             bymonth_z0_ll > input.z0[2] ~ input.z0[2],
#             TRUE ~ bymonth_z0_ll
#           )
#         ) -> df
#       
#       if(!"time_window_id" %in% names(df)) {
#         df <- df %>%
#           mutate(time_window_id = row_number())
#       }
#       
#       df
#     }
#     bymonth_alpha_z0_comb<-bymonth_alpha_z0_comb_fun()
#     
#     winddata_mean_bymonth_comb_fun <- function(){
#       #print("winddata_mean_bymonth_comb")
#       data_from_cron_all_comb$winddata_mean %>% 
#         select(-contains("WD")) %>% 
#         mutate(month = date_time %>% 
#                  lubridate::month(label = TRUE)) %>% 
#         dplyr::select(-c(date_time,time_window_id)) %>% 
#         group_by(month) %>% 
#         summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), 
#                                                           mean, na.rm = TRUE), .groups = 'drop') %>% 
#         mutate(time_window_id = row_number())
#     }
#     winddata_mean_bymonth_comb<-winddata_mean_bymonth_comb_fun()
#     
#     bymonth_winddata_mean_az_comb_fun <- function(){
#       #print("bymonth_winddata_mean_az_comb")
#       winddata_mean_bymonth_comb %>% 
#         left_join(bymonth_alpha_z0_comb, 
#                   by = "time_window_id")
#     }
#     bymonth_winddata_mean_az_comb<-bymonth_winddata_mean_az_comb_fun()
#     
#     
#     winddata_mean_download_tsv_2_comb_fun <- function(){
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       windsensor_input_comb -> windsensor_input_comb_super
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(windsensor_input_comb),contains("wd"))) %>%
#           arrange(date_time) %>%
#           mutate(time_window_id = row_number()) %>%
#           rename("WD" = all_of(starts_with("wd"))) -> wsmean
#       } else {
#         tibble() -> wsmean
#       }
#       wsmean
#       
#     }
#     winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
#     
#     bymonth_predicted_power_law_comb_fun <- function(){
#       #print("bymonth_predicted_power_law")
#       
#       new_heights %>% 
#         map_dfc(add_col_to_df, 
#                 bymonth_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bymonth_alpha_pl") %>% 
#         mutate(time_window_id = row_number())
#     }
#     bymonth_predicted_power_law_comb<-bymonth_predicted_power_law_comb_fun()
#     
#     bymonth_predicted_log_law_comb_fun <- function (){
#       
#       #print("bymonth_predicted_log_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 bymonth_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bymonth_z0_ll") %>% 
#         mutate(time_window_id = row_number())
#     }
#     bymonth_predicted_log_law_comb<-bymonth_predicted_log_law_comb_fun()
#     
#     
#     
#     bymonth_master_comb_fun  <- function(){
#       #print("bymonth_master")
#       bymonth_winddata_mean_az_comb %>% 
#         left_join(left_join(bymonth_predicted_power_law_comb,
#                             bymonth_predicted_log_law_comb)) 
#       
#     }
#     bymonth_master_comb<-bymonth_master_comb_fun()
#     
#     bymonth_momm_comb_fun <-  function(){
#       
#       
#       # list(bymonth_winddata_mean_az(),
#       #      winddata_mean_download_tsv_2(),
#       #      new_heights,
#       #      optimal_heights_rec_comb)->mylist_super
#       
#       bymonth_winddata_mean_az_comb  %>%
#         select(c(ts,month,bymonth_alpha_pl))->monthz
#       
#       winddata_mean_download_tsv_2_comb %>%
#         select(-contains("WD")) %>%
#         mutate(month = date_time %>%
#                  lubridate::month(label = TRUE)) %>%
#         mutate(time_window_id= row_number())  -> timeseries_bymonth
#       
#       timeseries_bymonth %>%
#         left_join(monthz, by="month") ->timeseries_bymonth_all
#       
#       
#       
#       
#       
#       #get_tab_alldata_power_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
#       vector_momm_pl = c()
#       vector_mean_pl = c()
#       new_heights->target_heights
#       
#       for(i in 1:length(target_heights)){
#         
#         target_heights[i] %>% 
#           as.numeric() %>%
#           map_dfc(add_col_to_df,
#                   timeseries_bymonth_all,
#                   target_heights[i] %>% as.numeric() %>%
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% as.numeric() %>%
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>%
#                     parse_number(),
#                   "bymonth_alpha_pl") %>%
#           mutate(time_window_id = row_number())-> predicted_windspeed_bymonth1
#         
#         timeseries_bymonth_all %>%
#           left_join(predicted_windspeed_bymonth1, by="time_window_id") -> data_for_momm_bymonth
#         
#         data_for_momm_bymonth %>%
#           select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
#           pull() %>%
#           mean(na.rm = T)->simple_mean_bymonth
#         vector_mean_pl <- c(vector_mean_pl, simple_mean_bymonth)
#         
#         get_tab_alldata_power_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
#         get_method_momm(tab_alldata_bymonth) -> bymonth_momm 
#         vector_momm_pl <- c(vector_momm_pl, bymonth_momm)
#       }
#       
#       
#       
#       
#       bymonth_momm_vector_pl = tibble("Law" = "power",
#                                       "Height [M]" = new_heights,
#                                       "Windspeed [m/s]" = vector_mean_pl,
#                                       "MoMM [m/s]" = vector_momm_pl)
#       #get_method_momm(tab_alldata_bymonth) -> bymonth_momm
#       
#       
#       
#       bymonth_winddata_mean_az_comb  %>%
#         select(c(ts,month,bymonth_z0_ll))->monthz
#       
#       winddata_mean_download_tsv_2_comb %>%
#         select(-contains("WD")) %>%
#         mutate(month = date_time %>%
#                  lubridate::month(label = TRUE)) %>%
#         mutate(time_window_id= row_number())  -> timeseries_bymonth
#       
#       timeseries_bymonth %>%
#         left_join(monthz, by="month") ->timeseries_bymonth_all
#       
#       
#       
#       
#       #get_tab_alldata_log_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
#       vector_momm_ll = c()
#       vector_mean_ll = c()
#       new_heights->target_heights
#       for(i in 1:length(target_heights)){
#         
#         target_heights[i] %>% 
#           as.numeric() %>%
#           map_dfc(add_col_to_df_log_law,
#                   timeseries_bymonth_all,
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                     parse_number(),
#                   "bymonth_z0_ll") %>%
#           mutate(time_window_id = row_number())-> predicted_windspeed_bymonth
#         
#         timeseries_bymonth_all %>%
#           left_join(predicted_windspeed_bymonth, by="time_window_id") -> data_for_momm_bymonth
#         
#         data_for_momm_bymonth %>%
#           select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
#           pull() %>%
#           mean(na.rm = T)->simple_mean_bymonth
#         vector_mean_ll <- c(vector_mean_ll, simple_mean_bymonth)
#         
#         get_tab_alldata_log_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
#         get_method_momm(tab_alldata_bymonth) -> bymonth_momm 
#         vector_momm_ll <- c(vector_momm_ll, bymonth_momm)
#       }
#       
#       
#       
#       
#       bymonth_momm_vector_ll = tibble("Law" = "log",
#                                       "Height [M]" = new_heights,
#                                       "Windspeed [m/s]" = vector_mean_ll,
#                                       "MoMM [m/s]" = vector_momm_ll)
#       
#       rbind(bymonth_momm_vector_pl, bymonth_momm_vector_ll) -> bymonth_momm_tibble
#       
#       
#       
#     }
#     bymonth_momm_comb<-bymonth_momm_comb_fun()
#     
#     # by month download plot reactives =================
#     
#     month_threshold_rec_fun <- function(){
#       print("month threshold")
#       
#       data_from_cron_all_comb$winddata_mean0 %>%
#         colnames() -> wscols
#       wscols %>%
#         enframe() %>%
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(windsensor_input_comb),contains("wd")))  -> df
#         
#         if(input.drop_na_check == T){
#           print("yellow")
#           df %>%
#             drop_na(-c(contains("wd"))) -> df
#         }
#         
#         df %>%
#           get_month_threshold_table(windsensor_input_comb)%>%
#           get_month_threshold(0) %>% select(month)-> with_cap
#         data_from_cron_all_comb$winddata_mean0 %>%
#           get_month_threshold_table(windsensor_input_comb)%>%
#           get_month_threshold(0) %>% select(month)->without_cap
#         inner_join(with_cap,without_cap,by=c("month"="month")) %>% pull(month) %>% as.vector()
#       } else {
#         NA
#       }
#     }
#     month_threshold_rec <- month_threshold_rec_fun()
#     
#     bymonth_alpha_bar_graph_fun <- function(){
#       print("bymonth_alpha_bar_graph")
#       bymonth_master_comb -> bymonth_master
#       max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table
#       month_threshold_rec -> month_threshold
#       create_bymonth_alpha_bar_graph(bymonth_master,
#                                      max_height_sensor_name_optimal_table,
#                                      month_threshold,client_mast_name_rec,"ByMonth Alpha Plot")
#     }
#     bymonth_alpha_bar_graph <- bymonth_alpha_bar_graph_fun()
#     dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb]))
#     
#     tryCatch({
#       month_alpha_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Bar-Graph.png")
#       ggsave(month_alpha_plot_location,plot = bymonth_alpha_bar_graph + add_theme_plot,width = 20,height = 15,units = "in",dpi = 100)
#       add_logo(month_alpha_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(month_alpha_plot_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       month_alpha_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Bar-Graph.png")
#       ggsave(month_alpha_plot_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     
#     ridge_plot_all_month_fun <- function(){
#       print("ridge_plot_all_month")
#       ts_master_comb -> ts_master_data 
#       month_threshold_rec -> month_threshold 
#       
#       system_name <- client_mast_name_rec
#       
#       ts_master_data %>% 
#         create_ridge_plot_all_month(month_threshold,input.alpha,system_name,"All Month Ridge Plot")
#     }
#     ridge_plot_all_month <- ridge_plot_all_month_fun()
#     
#     tryCatch({
#       month_ridge_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Ridgeline-Plot.png")
#       ggsave(month_ridge_location,plot = ridge_plot_all_month + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(month_ridge_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(month_ridge_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       month_ridge_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Ridgeline-Plot.png")
#       ggsave(month_ridge_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     
#     bymonth_predicted_power_law_transposed_fun <- function(){
#       print("bymonth_predicted_power_law_transposed")
#       bymonth_predicted_power_law_comb %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number()) 
#     }
#     bymonth_predicted_power_law_transposed <- bymonth_predicted_power_law_transposed_fun()
#     
#     bymonth_predicted_log_law_transposed_fun <- function(){
#       print("bymonth_predicted_log_law_transposed")
#       bymonth_predicted_log_law_comb %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number()) 
#     }
#     bymonth_predicted_log_law_transposed <- bymonth_predicted_log_law_transposed_fun()
#     
#     bymonth_predicted_transposed_fun <- function(){
#       print("bymonth_predicted_transposed")
#       
#       bymonth_predicted_power_law_transposed %>% 
#         left_join(bymonth_predicted_log_law_transposed, 
#                   by = c("height", "time_window_id")) %>% 
#         dplyr::select(height,time_window_id, 
#                       predicted_wind_speeds_pl,predicted_wind_speeds_ll) %>% 
#         pivot_longer(-c(height,time_window_id), 
#                      names_to = "law",values_to = "ws") 
#     }
#     bymonth_predicted_transposed <- bymonth_predicted_transposed_fun()
#     
#     bymonth_predicted_power_law_ml_fun <- function(){
#       print("bymonth_predicted_power_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df, 
#                 bymonth_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bymonth_alpha_pl_capped") %>% 
#         mutate(time_window_id = row_number())
#     }
#     bymonth_predicted_power_law_ml <- bymonth_predicted_power_law_ml_fun()
#     
#     bymonth_predicted_log_law_ml_fun <- function(){
#       print("bymonth_predicted_log_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 bymonth_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bymonth_z0_ll_capped") %>% 
#         mutate(time_window_id = row_number())
#     } 
#     bymonth_predicted_log_law_ml <- bymonth_predicted_log_law_ml_fun()
#     
#     bymonth_predicted_power_law_transposed_ml_fun <- function(){
#       print("bymonth_predicted_power_law_transposed_ml")
#       bymonth_predicted_power_law_ml %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number()) 
#     }
#     bymonth_predicted_power_law_transposed_ml <- bymonth_predicted_power_law_transposed_ml_fun()
#     
#     
#     bymonth_predicted_log_law_transposed_ml_fun <- function(){
#       print("bymonth_predicted_log_law_transposed_ml")
#       bymonth_predicted_log_law_ml %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number()) 
#     }
#     bymonth_predicted_log_law_transposed_ml <- bymonth_predicted_log_law_transposed_ml_fun()
#     
#     
#     bymonth_predicted_transposed_ml_fun <- function(){
#       print("bymonth_predicted_transposed_ml")
#       bymonth_predicted_power_law_transposed_ml %>% 
#         left_join(bymonth_predicted_log_law_transposed_ml, 
#                   by = c("height", "time_window_id")) %>% 
#         select(height,time_window_id, 
#                predicted_wind_speeds_pl,
#                predicted_wind_speeds_ll) %>% 
#         pivot_longer(-c(height,time_window_id), 
#                      names_to = "law",
#                      values_to = "ws") 
#     }
#     bymonth_predicted_transposed_ml <- bymonth_predicted_transposed_ml_fun()
#     
#     ws_bymonth_fun <- function(){
#       print("ws_bymonth")
#       
#       winddata_mean_bymonth_comb %>% 
#         pivot_longer(-c(ts,month,time_window_id), 
#                      names_to = "sensor", 
#                      values_to = "ws") %>% 
#         separate(sensor, 
#                  into = c("c1","ht","stat","m","s"), 
#                  sep = "_", 
#                  convert = TRUE) %>%
#         dplyr::select(-c(c1,stat,m,s)) %>% 
#         filter(ws > 0) %>%
#         mutate(x = log(ht),
#                yp = log(ws)) 
#     }
#     ws_bymonth <- ws_bymonth_fun()
#     
#     bymonth_predicted_transposed_filtered_plot_fun <- function() {
#       bymonth_predicted_transposed %>% 
#         left_join(ws_bymonth %>% 
#                     dplyr::select(month,time_window_id) %>% 
#                     unique(),
#                   by = "time_window_id") %>% 
#         mutate(law = law %>% 
#                  factor() %>% 
#                  fct_recode("Power Law" = "predicted_wind_speeds_pl",
#                             "Log Law" = "predicted_wind_speeds_ll"))
#       
#     }
#     bymonth_predicted_transposed_filtered_plot <- bymonth_predicted_transposed_filtered_plot_fun()
#     
#     
#     bymonth_predicted_transposed_filtered_ml_plot_fun <- function(){
#       bymonth_predicted_transposed_ml %>% 
#         left_join(ws_bymonth %>% 
#                     select(month,time_window_id) %>% 
#                     unique(),
#                   by = "time_window_id")
#     }
#     bymonth_predicted_transposed_filtered_ml_plot <- bymonth_predicted_transposed_filtered_ml_plot_fun()
#     
#     plot_all_month_funcX <- function() {
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }       
#       
#       month_threshold <- month_threshold_rec
#       
#       plotsx <- c()
#       i <- 1
#       for (m in month_threshold){
#         plotsx[[i]] <- local({
#           bymonth_predicted_transposed_filtered_plot %>%
#             filter(month %in% m) -> bymonth_predicted_transposed_filtered
#           bymonth_predicted_transposed_filtered_ml_plot %>%
#             filter(month %in% m) -> bymonth_predicted_transposed_filtered_ml
#           
#           ws_bymonth %>%
#             filter(month %in% m) %>%
#             create_bymonth_plot(bymonth_predicted_transposed_filtered,
#                                 bymonth_predicted_transposed_filtered_ml,
#                                 heights_rec,
#                                 hts_for_computation_reactive_comb %>% as.numeric(),
#                                 new_height,client_mast_name_rec,"ByMonth Plots") 
#           
#         })
#         
#         i <- i + 1 
#         
#       }
#       return(plotsx)
#       
#     }
#     
#     plot_all_month_funcY <- function() { 
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }    
#       plotsy <- c()
#       plotsy[[1]] <- local({
#         
#         ws_bymonth %>%
#           create_bymonth_plot(bymonth_predicted_transposed_filtered_plot,
#                               bymonth_predicted_transposed_filtered_ml_plot,
#                               heights_rec,
#                               hts_for_computation_reactive_comb %>% as.numeric(),
#                               new_height,client_mast_name_rec,"ByMonth Plots")
#       })
#       
#       
#       return(plotsy)
#       
#     }
#     grid_plot_all_month_funcX <- function() { 
#       month_threshold <- month_threshold_rec
#       plotsx <- c()
#       i <- 1
#       for (m in month_threshold){
#         plotsx[[i]] <- local({
#           ts_master_comb  %>% 
#             create_grid_plot_selected_bymonth_max_ht(input.bin_frequency_bymonth,
#                                                      input.alpha,
#                                                      input.bymonth_select=m,
#                                                      max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByMonth Distribution Plots") 
#         })
#         
#         i <- i + 1 
#       }
#       return(plotsx)
#       
#     }
#     
#     
#     grid_plot_all_month_funcY <- function() { 
#       month_threshold <- month_threshold_rec
#       plotsy <- c()
#       plotsy[[1]] <- local({ts_master_comb  %>%
#           create_grid_plot_selected_bymonth_max_ht(input.bin_frequency_bymonth,
#                                                    input.alpha,
#                                                    month_threshold,
#                                                    max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByMonth Distribution Plots")
#       })
#       
#       
#       return(plotsy)
#       
#     }
#     
#     tryCatch({
#       print("Month (All Data)")
#       
#       MonthplotsX <- plot_all_month_funcX()
#       MonthplotsY <- plot_all_month_funcY()
#       
#       GridMonthplotsX <- grid_plot_all_month_funcX()
#       GridMonthplotsY <- grid_plot_all_month_funcY()
#       
#       month_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Shear-Profile-Plots.png")
#       ggsave(month_location1, plot = MonthplotsY[[1]] + add_theme_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(month_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(month_location1)
#       
#       month_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Distribution-plots.png")
#       ggsave(month_location2, plot = GridMonthplotsY[[1]] + add_theme_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(month_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(month_location2)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       month_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Shear-Profile-Plots.png")
#       ggsave(month_location1, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#       month_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Distribution-plots.png")
#       ggsave(month_location2, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     
#     
#     ##################################### By Direction reactives ############################
#     
#     bydirection_alpha_z0_comb_fun <-function(){
#       #print("bydirection_alpha_z0_comb")
#       # input.alpha <- req(input$alpha) %>% as.numeric()
#       # input.z0 <- req(input$z0) %>% as.numeric()
#       data_from_cron_all_comb$by_direction_method_from_cron %>% 
#         mutate(
#           bydirection_alpha_pl_capped = case_when(
#             bydirection_alpha_pl < input.alpha[1] ~ input.alpha[1],
#             bydirection_alpha_pl > input.alpha[2] ~ input.alpha[2],
#             TRUE ~ bydirection_alpha_pl
#           ),
#           bydirection_z0_ll_capped = case_when(
#             bydirection_z0_ll < input.z0[1] ~ input.z0[1],
#             bydirection_z0_ll > input.z0[2] ~ input.z0[2],
#             TRUE ~ bydirection_z0_ll
#           ),
#           direction_id = row_number()
#         )
#     }
#     bydirection_alpha_z0_comb<-bydirection_alpha_z0_comb_fun()
#     
#     winddata_mean_bydirection_comb_fun <- function(){
#       #print("winddata_mean_bydirection_comb")
#       c("N","NNE","NE","ENE","E","ESE",
#         "SE","SSE","S","SSW","SW","WSW",
#         "W","WNW","NW","NNW") -> direction_levels
#       data_from_cron_all_comb$winddata_mean %>% 
#         dplyr::select(-c(date_time,
#                          time_window_id)) %>%  
#         rename("WD" = all_of(starts_with("WD"))) %>% 
#         mutate(
#           direction = case_when(
#             WD >= 0 & WD < 11.25 ~ "N",
#             WD >= 11.25 & WD < 33.75 ~ "NNE",
#             WD >= 33.75 & WD < 56.25 ~ "NE",
#             WD >= 56.25 & WD < 78.75 ~ "ENE",
#             WD >= 78.75 & WD < 101.25 ~ "E",
#             WD >= 101.25 & WD < 123.75 ~ "ESE",
#             WD >= 123.75 & WD < 146.25 ~ "SE",
#             WD >= 146.25 & WD < 168.75 ~ "SSE",
#             WD >= 168.75 & WD < 191.25 ~ "S",
#             WD >= 191.25 & WD < 213.75 ~ "SSW",
#             WD >= 213.75 & WD < 236.25 ~ "SW",
#             WD >= 236.25 & WD < 258.75 ~ "WSW",
#             WD >= 258.75 & WD < 281.25 ~ "W",
#             WD >= 281.25 & WD < 303.75 ~ "WNW",
#             WD >= 303.75 & WD < 326.25 ~ "NW",
#             WD >= 326.25 & WD < 348.75 ~ "NNW",
#             WD >= 348.75 & WD <= 360 ~ "N",
#             WD %>% is.na() ~ "NA",
#             TRUE     ~ "NA"
#           )
#         ) %>% 
#         group_by(direction) %>%
#         mutate(direction = factor(direction, levels = direction_levels))%>% 
#         arrange(direction) %>% 
#         summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), 
#                                                           mean, na.rm = TRUE), .groups = 'drop') %>% 
#         mutate(direction_id = row_number())
#     }
#     winddata_mean_bydirection_comb<-winddata_mean_bydirection_comb_fun()
#     
#     bydirection_winddata_mean_az_comb_fun <- function(){
#       #print("bydirection_winddata_mean_az_comb")
#       winddata_mean_bydirection_comb %>% 
#         left_join(bydirection_alpha_z0_comb, 
#                   by = "direction_id")
#     }
#     bydirection_winddata_mean_az_comb<-bydirection_winddata_mean_az_comb_fun()
#     
#     winddata_mean_download_tsv_2_comb_fun <- function(){
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       windsensor_input_comb -> windsensor_input_comb_super
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(windsensor_input_comb),contains("wd"))) %>%
#           arrange(date_time) %>%
#           mutate(time_window_id = row_number()) %>%
#           rename("WD" = all_of(starts_with("wd"))) -> wsmean
#       } else {
#         tibble() -> wsmean
#       }
#       wsmean
#       
#     }
#     winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
#     
#     
#     bydirection_predicted_power_law_comb_fun <- function(){
#       #print("bydirection_predicted_power_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df, 
#                 bydirection_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bydirection_alpha_pl") %>% 
#         mutate(direction_id = row_number())
#     }
#     bydirection_predicted_power_law_comb <-bydirection_predicted_power_law_comb_fun()
#     
#     bydirection_predicted_log_law_comb_fun <- function(){
#       #print("bydirection_predicted_log_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 bydirection_winddata_mean_az_comb_fun(),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bydirection_z0_ll") %>% 
#         mutate(direction_id = row_number())
#     }
#     bydirection_predicted_log_law_comb<-bydirection_predicted_log_law_comb_fun()
#     
#     bydirection_master_fun <- function(){
#       #print("bydirection_master")
#       bydirection_winddata_mean_az_comb %>% 
#         left_join(left_join(bydirection_predicted_power_law_comb,
#                             bydirection_predicted_log_law_comb))
#     }
#     bydirection_master<-bydirection_master_fun()
#     
#     bydirection_momm_comb_fun <- function(){
#       bydirection_winddata_mean_az_comb %>%
#         select(c(ts,direction,bydirection_alpha_pl)) -> directionz
#       winddata_mean_download_tsv_2_comb %>%
#         dplyr::select(-time_window_id) %>%
#         rename("WD" = all_of(starts_with("WD"))) %>%
#         mutate(
#           direction = case_when(
#             WD >= 0 & WD < 11.25 ~ "N",
#             WD >= 11.25 & WD < 33.75 ~ "NNE",
#             WD >= 33.75 & WD < 56.25 ~ "NE",
#             WD >= 56.25 & WD < 78.75 ~ "ENE",
#             WD >= 78.75 & WD < 101.25 ~ "E",
#             WD >= 101.25 & WD < 123.75 ~ "ESE",
#             WD >= 123.75 & WD < 146.25 ~ "SE",
#             WD >= 146.25 & WD < 168.75 ~ "SSE",
#             WD >= 168.75 & WD < 191.25 ~ "S",
#             WD >= 191.25 & WD < 213.75 ~ "SSW",
#             WD >= 213.75 & WD < 236.25 ~ "SW",
#             WD >= 236.25 & WD < 258.75 ~ "WSW",
#             WD >= 258.75 & WD < 281.25 ~ "W",
#             WD >= 281.25 & WD < 303.75 ~ "WNW",
#             WD >= 303.75 & WD < 326.25 ~ "NW",
#             WD >= 326.25 & WD < 348.75 ~ "NNW",
#             WD >= 348.75 & WD <= 360 ~ "N",
#             WD %>% is.na() ~ "NA",
#             TRUE     ~ "NA"
#           )
#         ) %>%
#         mutate(time_window_id = row_number()) -> timeseries_bydirection
#       
#       timeseries_bydirection %>%
#         left_join(directionz, by="direction")  -> timeseries_bydirection_all
#       vector_mean_pl <- c()
#       vector_momm_pl <- c()
#       new_heights->target_heights
#       
#       for(i in 1:length(target_heights)){
#         target_heights[i] %>% 
#           as.numeric() %>%
#           map_dfc(add_col_to_df,
#                   timeseries_bydirection_all,
#                   target_heights[i] %>% as.numeric() %>%
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% as.numeric() %>%
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>%
#                     parse_number(),
#                   "bydirection_alpha_pl") %>%
#           mutate(time_window_id = row_number())-> predicted_windspeed_bydirection1
#         timeseries_bydirection_all %>%
#           left_join(predicted_windspeed_bydirection1, by="time_window_id") %>%
#           mutate(month = date_time %>%
#                    lubridate::month(label = TRUE)) -> data_for_momm_bydirection
#         data_for_momm_bydirection %>%
#           select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
#           pull() %>%
#           mean(na.rm = T) -> simple_mean_bydirection
#         vector_mean_pl <- c(vector_mean_pl, simple_mean_bydirection)
#         
#         get_tab_alldata_power_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
#         get_method_momm(tab_alldata_bydirection) -> bydirection_momm_pl
#         vector_momm_pl <- c(vector_momm_pl, bydirection_momm_pl)
#       }
#       
#       
#       
#       bydirection_momm_vector_pl = tibble("Law" = "power",
#                                           "Height [M]" = new_heights,
#                                           "Windspeed [m/s]" = vector_mean_pl,
#                                           "MoMM [m/s]" = vector_momm_pl)
#       
#       bydirection_winddata_mean_az_comb %>%
#         select(c(ts,direction,bydirection_z0_ll)) -> directionz
#       
#       winddata_mean_download_tsv_2_comb %>%
#         dplyr::select(-time_window_id) %>%
#         rename("WD" = all_of(starts_with("WD"))) %>%
#         mutate(
#           direction = case_when(
#             WD >= 0 & WD < 11.25 ~ "N",
#             WD >= 11.25 & WD < 33.75 ~ "NNE",
#             WD >= 33.75 & WD < 56.25 ~ "NE",
#             WD >= 56.25 & WD < 78.75 ~ "ENE",
#             WD >= 78.75 & WD < 101.25 ~ "E",
#             WD >= 101.25 & WD < 123.75 ~ "ESE",
#             WD >= 123.75 & WD < 146.25 ~ "SE",
#             WD >= 146.25 & WD < 168.75 ~ "SSE",
#             WD >= 168.75 & WD < 191.25 ~ "S",
#             WD >= 191.25 & WD < 213.75 ~ "SSW",
#             WD >= 213.75 & WD < 236.25 ~ "SW",
#             WD >= 236.25 & WD < 258.75 ~ "WSW",
#             WD >= 258.75 & WD < 281.25 ~ "W",
#             WD >= 281.25 & WD < 303.75 ~ "WNW",
#             WD >= 303.75 & WD < 326.25 ~ "NW",
#             WD >= 326.25 & WD < 348.75 ~ "NNW",
#             WD >= 348.75 & WD <= 360 ~ "N",
#             WD %>% is.na() ~ "NA",
#             TRUE     ~ "NA"
#           )
#         ) %>%
#         mutate(time_window_id = row_number()) -> timeseries_bydirection
#       
#       timeseries_bydirection %>%
#         left_join(directionz, by="direction")  -> timeseries_bydirection_all
#       
#       
#       
#       vector_mean_ll <- c()
#       vector_momm_ll <- c()
#       new_heights->target_heights
#       
#       for(i in 1:length(target_heights)){
#         
#         target_heights[i] %>% 
#           as.numeric() %>%
#           map_dfc(add_col_to_df_log_law,
#                   timeseries_bydirection_all,
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                     parse_number(),
#                   "bydirection_z0_ll") %>%
#           mutate(time_window_id = row_number())-> predicted_windspeed_bydirection
#         
#         #print("Direction done...")
#         timeseries_bydirection_all %>%
#           left_join(predicted_windspeed_bydirection, by="time_window_id") %>%
#           mutate(month = date_time %>%
#                    lubridate::month(label = TRUE)) -> data_for_momm_bydirection
#         
#         data_for_momm_bydirection %>%
#           select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
#           pull() %>%
#           mean(na.rm = T) -> simple_mean_bydirection
#         
#         vector_mean_ll <- c(vector_mean_ll, simple_mean_bydirection)
#         
#         get_tab_alldata_log_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
#         get_method_momm(tab_alldata_bydirection) -> bydirection_momm_ll
#         
#         vector_momm_ll <- c(vector_momm_ll, bydirection_momm_ll)
#       }
#       
#       bydirection_momm_vector_ll = tibble("Law" = "log",
#                                           "Height [M]" = new_heights,
#                                           "Windspeed [m/s]" = vector_mean_ll,
#                                           "MoMM [m/s]" = vector_momm_ll)
#       
#       rbind(bydirection_momm_vector_pl, bydirection_momm_vector_ll) -> bydirection_tibble
#       
#     }
#     bydirection_momm_comb<-bydirection_momm_comb_fun()
#     
#     # By Direction Download plot Reactives ===========================
#     
#     
#     wdcheck_fun <- function(){
#       print("wdcheck")
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       
#       wscols %>% 
#         enframe() %>% 
#         mutate(wdcatch = value %>% str_detect("wd")) %>% 
#         filter(wdcatch == T) 
#     }
#     wdcheck<-wdcheck_fun()
#     
#     ws_bydirection_fun <- function(){
#       print("ws_bydirection")
#       winddata_mean_bydirection_comb %>% 
#         pivot_longer(-c(ts,direction,direction_id), 
#                      names_to = "sensor", 
#                      values_to = "ws") %>% 
#         separate(sensor, 
#                  into = c("c1","ht","stat","m","s"), 
#                  sep = "_", 
#                  convert = TRUE) %>%
#         dplyr::select(-c(c1,stat,m,s)) %>% 
#         filter(ws > 0) %>%
#         mutate(x = log(ht),
#                yp = log(ws))
#     }
#     ws_bydirection <-ws_bydirection_fun()
#     
#     direction_threshold_rec_fun <- function(){
#       print("direction threshold")
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       
#       if(nrow(wdcheck) != 0){
#         
#         wscols %>% 
#           enframe() %>% 
#           filter(value %in% windsensor_input_comb) -> check_data
#         
#         if(nrow(check_data) == length(windsensor_input_comb)){
#           data_from_cron_all_comb$winddata_mean0 %>%
#             dplyr::select(c(date_time,
#                             all_of(windsensor_input_comb),contains("wd"))) -> df
#           
#           if(input.drop_na_check == T){
#             
#             df %>% 
#               drop_na(-c(contains("wd"))) -> df
#           } 
#           
#           df %>%
#             get_direction_threshold_table(windsensor_input_comb)%>% 
#             get_direction_threshold(0) %>% select(direction)-> with_cap
#           data_from_cron_all_comb$winddata_mean0 %>%
#             get_direction_threshold_table(windsensor_input_comb)%>% 
#             get_direction_threshold(0) %>% select(direction)->without_cap
#           inner_join(with_cap,without_cap,by=c("direction"="direction")) %>% pull(direction) %>% as.vector()-> direction_dropdown
#           if("NA" %in% direction_dropdown){
#             direction_dropdown[!(direction_dropdown %in% "NA")] 
#           }else{
#             direction_dropdown 
#           }
#         } else {
#           NA
#         } 
#       } else {
#         NA
#       }
#       
#     }
#     direction_threshold_rec<-direction_threshold_rec_fun()
#     
#     
#     Bydirection_wind_rose_reac_fun <- function(){
#       if(nrow(wdcheck) != 0) {
#         bydirection_master -> bydirection.master
#         direction_threshold_rec -> direction.threshold
#         system_name <- client_mast_name_rec
#         bydirection.master %>%
#           create_windrose_graph(direction.threshold,system_name,"Wind Shear Rose") -> wind_rose_bydirection_max_ht
#         
#         # click_event$windrose <- wind_rose_bydirection_max_ht
#         
#         wind_rose_bydirection_max_ht
#       } else {
#         ggplot() +
#           labs(title = "NO VALID WD SENSOR")
#       }
#     }
#     Bydirection_wind_rose_reac<-Bydirection_wind_rose_reac_fun()
#     
#     dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb]))
#     print("report_plots_table_download_direction ================ 1111111")
#     tryCatch({
#       direction_windrose_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Shear-WindRose.png")
#       ggsave(direction_windrose_location,plot = Bydirection_wind_rose_reac + add_theme_plot,width = 15,height = 15,units = "in",dpi = 100)
#       add_logo(direction_windrose_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(direction_windrose_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       direction_windrose_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Shear-WindRose.png")
#       ggsave(direction_windrose_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     print("report_plots_table_download_direction ================ 22222222")
#     
#     
#     plotdirection_diurnal_fun <-  function(){
#       print("plotdirection_diurnal")
#       tryCatch({
#         if(nrow(req(wdcheck)) != 0){
#           if(length(req(windsensor_input_comb))> 1){
#             req(bydirection_master) %>% 
#               filter(direction !="NA") %>% 
#               create_bydirection_diurnal_master(req(max_height_sensor_name_optimal_table_rec)) -> bydirection_diurnal_master  
#             bydirection_diurnal_master %>% 
#               create_bydirection_diurnal_plot(client_mast_name_rec,"ByDirection Diurnal Plot") -> bydirection_diurnal_plot
#             
#             
#             return(bydirection_diurnal_plot)
#             
#           }
#         } else {
#           return(
#             ggplot() +
#               labs(title = "NO VALID WD SENSOR")
#           )
#         }
#       },error=function(e) {
#         print("plotdirection_diurnal Failed")
#         cat("ERROR :",conditionMessage(e), "\n")
#         
#         
#       })
#       
#       
#     }
#     
#     plotdirection_diurnal<-plotdirection_diurnal_fun()
#     
#     
#     tryCatch({
#       direction_diurnal_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Plot.png")
#       ggsave(direction_diurnal_location,plot = plotdirection_diurnal + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(direction_diurnal_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(direction_diurnal_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       direction_diurnal_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Plot.png")
#       ggsave(direction_diurnal_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     
#     
#     print("report_plots_table_download_direction ================ 333333333")
#     
#     
#     plot_direction_propotional_fun <- function(){
#       
#       print("plot_direction_propotional")
#       
#       if(nrow(req(wdcheck)) != 0) {
#         if(length(req(windsensor_input_comb))> 1){
#           req(ts_master_comb) %>% 
#             create_proportion_graph_bydirection(req(max_height_sensor_name_optimal_table_rec),client_mast_name_rec,"ByDirection Propotional Plot") -> proportion_graph_bydirection
#           
#           return(proportion_graph_bydirection)
#           
#           
#         }
#       } else {
#         return(ggplot() +
#                  labs(title = "NO VALID WD SENSOR")
#         )
#       }
#       
#     }
#     
#     plot_direction_propotional<-plot_direction_propotional_fun()
#     
#     
#     tryCatch({
#       direction_proportional_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Proportional-Plot.png")
#       ggsave(direction_proportional_location,plot = plot_direction_propotional + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(direction_proportional_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(direction_proportional_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       direction_proportional_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Proportional-Plot.png")
#       ggsave(direction_proportional_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     
#     
#     print("report_plots_table_download_direction ================ 444444444")
#     
#     bydirection_predicted_power_law_fun <- function(){
#       print("bydirection_predicted_power_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df, 
#                 bydirection_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bydirection_alpha_pl") %>% 
#         mutate(direction_id = row_number())
#     }
#     bydirection_predicted_power_law<-bydirection_predicted_power_law_fun()
#     
#     bydirection_predicted_power_law_transposed_fun <- function(){
#       print("bydirection_predicted_power_law_transposed")
#       bydirection_predicted_power_law %>% 
#         pivot_longer(-direction_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     bydirection_predicted_power_law_transposed<-bydirection_predicted_power_law_transposed_fun()
#     
#     
#     bydirection_predicted_log_law_fun <- function(){
#       print("bydirection_predicted_log_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 bydirection_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bydirection_z0_ll") %>% 
#         mutate(direction_id = row_number())
#     }
#     bydirection_predicted_log_law<-bydirection_predicted_log_law_fun()
#     
#     bydirection_predicted_log_law_transposed_fun <- function(){
#       print("bydirection_predicted_log_law_transposed")
#       bydirection_predicted_log_law %>% 
#         pivot_longer(-direction_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#       
#     }
#     bydirection_predicted_log_law_transposed<-bydirection_predicted_log_law_transposed_fun()
#     
#     bydirection_predicted_transposed_fun <- function(){
#       print("bydirection_predicted_transposed")
#       bydirection_predicted_power_law_transposed %>% 
#         left_join(bydirection_predicted_log_law_transposed, 
#                   by = c("height", "direction_id")) %>% 
#         select(height,direction_id, 
#                predicted_wind_speeds_pl,predicted_wind_speeds_ll) %>% 
#         pivot_longer(-c(height,direction_id), 
#                      names_to = "law",values_to = "ws")
#     }
#     bydirection_predicted_transposed<-bydirection_predicted_transposed_fun()
#     
#     bydirection_predicted_transposed_filtered_plot_fun <- function() {
#       bydirection_predicted_transposed %>% 
#         left_join(ws_bydirection %>% 
#                     dplyr::select(direction,direction_id) %>% 
#                     unique(),
#                   by = "direction_id") %>% 
#         mutate(law = law %>% 
#                  factor() %>% 
#                  fct_recode("Power Law" = "predicted_wind_speeds_pl",
#                             "Log Law" = "predicted_wind_speeds_ll"))
#       
#     }
#     bydirection_predicted_transposed_filtered_plot<-bydirection_predicted_transposed_filtered_plot_fun()
#     
#     
#     bydirection_predicted_power_law_ml_fun <- function(){
#       print("bydirection_predicted_power_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df, 
#                 bydirection_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bydirection_alpha_pl_capped") %>% 
#         mutate(direction_id = row_number()) 
#     }
#     bydirection_predicted_power_law_ml<-bydirection_predicted_power_law_ml_fun()
#     
#     bydirection_predicted_power_law_transposed_ml_fun <- function(){
#       print("bydirection_predicted_power_law_transposed_ml")
#       bydirection_predicted_power_law_ml %>% 
#         pivot_longer(-direction_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     bydirection_predicted_power_law_transposed_ml<-bydirection_predicted_power_law_transposed_ml_fun()
#     
#     
#     bydirection_predicted_log_law_ml_fun <- function(){
#       print("bydirection_predicted_log_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 bydirection_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "bydirection_z0_ll_capped") %>% 
#         mutate(direction_id = row_number()) 
#       
#       
#     }
#     bydirection_predicted_log_law_ml<-bydirection_predicted_log_law_ml_fun()
#     
#     bydirection_predicted_log_law_transposed_ml_fun <- function(){
#       print("bydirection_predicted_log_law_transposed_ml")
#       bydirection_predicted_log_law_ml %>% 
#         pivot_longer(-direction_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#       
#     }
#     bydirection_predicted_log_law_transposed_ml<-bydirection_predicted_log_law_transposed_ml_fun()
#     
#     bydirection_predicted_transposed_ml_fun <- function(){
#       print("bydirection_predicted_transposed_ml")
#       bydirection_predicted_power_law_transposed_ml %>% 
#         left_join(bydirection_predicted_log_law_transposed_ml, 
#                   by = c("height", "direction_id")) %>% 
#         select(height,direction_id, 
#                predicted_wind_speeds_pl,
#                predicted_wind_speeds_ll) %>% 
#         pivot_longer(-c(height,direction_id), 
#                      names_to = "law",
#                      values_to = "ws")
#     }
#     bydirection_predicted_transposed_ml<-bydirection_predicted_transposed_ml_fun()
#     
#     bydirection_predicted_transposed_filtered_ml_plot_fun <- function(){
#       bydirection_predicted_transposed_ml %>% 
#         left_join(ws_bydirection %>% 
#                     select(direction,direction_id) %>% 
#                     unique(),
#                   by = "direction_id") 
#     }
#     bydirection_predicted_transposed_filtered_ml_plot<-bydirection_predicted_transposed_filtered_ml_plot_fun()
#     
#     plot_all_direction_funcX_fun <- function() {
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }       
#       
#       direction_threshold <- direction_threshold_rec
#       
#       plotsx <- c()
#       
#       i <- 1
#       for (d in direction_threshold){
#         plotsx[[i]] <- local({
#           bydirection_predicted_transposed_filtered_plot %>%
#             filter(direction %in% d) -> bydirection_predicted_transposed_filtered
#           bydirection_predicted_transposed_filtered_ml_plot %>%
#             filter(direction %in% d) -> bydirection_predicted_transposed_filtered_ml
#           
#           ws_bydirection %>%
#             filter(direction %in% d) %>%
#             create_bydirection_plot(bydirection_predicted_transposed_filtered, 
#                                     bydirection_predicted_transposed_filtered_ml,
#                                     heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
#                                     new_height,client_mast_name_rec,"ByDirection Plots") 
#           
#         })
#         
#         i <- i + 1 
#         
#       }
#       return(plotsx)
#       
#     }
#     plot_all_direction_funcX<-plot_all_direction_funcX_fun()
#     
#     plot_all_direction_funcY_fun <- function(){ 
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }    
#       plotsy <- c()
#       plotsy[[1]] <- local({
#         
#         ws_bydirection %>%
#           create_bydirection_plot(bydirection_predicted_transposed_filtered_plot, 
#                                   bydirection_predicted_transposed_filtered_ml_plot,
#                                   heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
#                                   new_height,client_mast_name_rec,"ByDirection Plots") 
#       })
#       
#       
#       return(plotsy)
#       
#     }
#     plot_all_direction_funcY<-plot_all_direction_funcY_fun()
#     
#     tryCatch({
#       print("Direction (All Data)")
#       DirectionplotsX <- plot_all_direction_funcX
#       DirectionplotsY <- plot_all_direction_funcY
#       
#       direction_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Profile-Plots.png")
#       ggsave(direction_location1, plot = DirectionplotsY[[1]] + add_theme_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(direction_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(direction_location1)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       direction_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Profile-Plots.png")
#       ggsave(direction_location1, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     }) 
#     
#     #####################plot 5 by direction reactives ###############################
#     
#     
#     grid_plot_all_direction_funcX_fun <- function() { 
#       direction_threshold <- direction_threshold_rec
#       plotsx <- c()
#       i <- 1
#       for (d in direction_threshold){
#         plotsx[[i]] <- local({
#           ts_master_comb  %>% 
#             create_grid_plot_selected_bydirection_max_ht(req(winddata_mean),
#                                                          input.alpha,
#                                                          input.bin3, 
#                                                          d,
#                                                          max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByDirection Distribution Plots") 
#           
#         })
#         
#         i <- i + 1 
#         
#       }
#       return(plotsx)
#       
#     }
#     grid_plot_all_direction_funcX <-grid_plot_all_direction_funcX_fun()
#     
#     grid_plot_all_direction_funcY_fun <- function() { 
#       direction_threshold <- direction_threshold_rec
#       plotsy <- c()
#       plotsy[[1]] <- local({ts_master_comb %>%
#           create_grid_plot_selected_bydirection_max_ht(req(winddata_mean),
#                                                        input.alpha,
#                                                        input.bin3, 
#                                                        direction_threshold,
#                                                        max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByDirection Distribution Plots") 
#         
#       })
#       
#       return(plotsy)
#       
#     }
#     grid_plot_all_direction_funcY<-grid_plot_all_direction_funcY_fun()
#     
#     print("Grid Direction (All Data)")
#     tryCatch({
#       
#       GridDirectionplotsX <- grid_plot_all_direction_funcX
#       GridDirectionplotsY <- grid_plot_all_direction_funcY
#       
#       
#       direction_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Distribution-plots.png")
#       ggsave(direction_location2, plot = GridDirectionplotsY[[1]] + add_theme_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(direction_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(direction_location2)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       direction_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Distribution-plots.png")
#       ggsave(direction_location2, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     
#     #################################### By Hour Reactives ###################################
#     
#     byhour_alpha_z0_comb_fun <- function(){
#       #print("byhour_alpha_z0_comb")
#       
#       # input$alpha %>% as.numeric() -> input.alpha
#       # input$z0 %>% as.numeric() -> input.z0
#       
#       data_from_cron_all_comb$by_hour_cron_data %>% 
#         mutate(
#           byhour_alpha_pl_capped = case_when(
#             byhour_alpha_pl < input.alpha[1] ~ input.alpha[1],
#             byhour_alpha_pl > input.alpha[2] ~ input.alpha[2],
#             TRUE ~ byhour_alpha_pl
#           ),
#           byhour_z0_ll_capped = case_when(
#             byhour_z0_ll < input.z0[1] ~ input.z0[1],
#             byhour_z0_ll > input.z0[2] ~ input.z0[2],
#             TRUE ~ byhour_z0_ll
#           ),
#           time_window_id = row_number()
#         ) 
#     }
#     byhour_alpha_z0_comb<-byhour_alpha_z0_comb_fun()
#     
#     winddata_mean_byhour_comb_fun <- function(){
#       #print("winddata_mean_byhour_comb")
#       data_from_cron_all_comb$winddata_mean %>% 
#         select(-contains("WD")) %>% 
#         mutate(hour = date_time %>% hour()) %>% 
#         dplyr::select(-c(date_time,time_window_id)) %>% 
#         group_by(hour) %>% 
#         summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(req(windsensor_input_comb)), mean, na.rm = TRUE), .groups = 'drop') %>% 
#         mutate(time_window_id = row_number()) 
#       
#     }
#     winddata_mean_byhour_comb<-winddata_mean_byhour_comb_fun()
#     
#     byhour_winddata_mean_az_comb_fun <- function(){
#       #print("byhour_winddata_mean_az_comb")
#       winddata_mean_byhour_comb %>% 
#         left_join(byhour_alpha_z0_comb, 
#                   by = "time_window_id") 
#     }
#     byhour_winddata_mean_az_comb<-byhour_winddata_mean_az_comb_fun()
#     
#     winddata_mean_download_tsv_2_comb_fun <- function(){
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols
#       windsensor_input_comb -> windsensor_input_comb_super
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         
#         data_from_cron_all_comb$winddata_mean0 %>%
#           dplyr::select(c(date_time,
#                           all_of(windsensor_input_comb),contains("wd"))) %>%
#           arrange(date_time) %>%
#           mutate(time_window_id = row_number()) %>%
#           rename("WD" = all_of(starts_with("wd"))) -> wsmean
#       } else {
#         tibble() -> wsmean
#       }
#       wsmean
#       
#     }
#     winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
#     
#     byhour_predicted_power_law_comb_fun <- function(){
#       #print("byhour_predicted_power_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df, 
#                 byhour_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "byhour_alpha_pl") %>% 
#         mutate(time_window_id = row_number())
#     }
#     byhour_predicted_power_law_comb<-byhour_predicted_power_law_comb_fun()
#     
#     byhour_predicted_log_law_comb_fun <- function(){
#       #print("byhour_predicted_log_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 byhour_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "byhour_z0_ll") %>% 
#         mutate(time_window_id = row_number())
#     }
#     byhour_predicted_log_law_comb<-byhour_predicted_log_law_comb_fun()
#     
#     byhour_master_fun <- function(){
#       #print("byhour_master")
#       byhour_winddata_mean_az_comb %>% 
#         left_join(left_join(byhour_predicted_power_law_comb,
#                             byhour_predicted_log_law_comb)) 
#     }
#     byhour_master<-byhour_master_fun()
#     
#     byhour_momm_comb_fun <-  function(){
#       
#       byhour_winddata_mean_az_comb %>%
#         select(c(ts,hour,byhour_alpha_pl,byhour_z0_ll))->hourz
#       
#       winddata_mean_download_tsv_2_comb %>%
#         select(-contains("WD")) %>%
#         mutate(hour = date_time %>% hour()) -> timeseries_byhour
#       
#       timeseries_byhour %>%
#         left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all
#       
#       
#       vector_mean_pl = c()
#       vector_momm_pl = c()
#       #get_tab_alldata_power_law(data_for_momm_byhour, req(new_heights)) -> tab_alldata_byhour
#       new_heights->target_heights
#       for(i in 1:length(target_heights)){
#         target_heights[i] %>%
#           as.numeric() %>%
#           map_dfc(add_col_to_df,
#                   timeseries_byhour_all,
#                   target_heights[i] %>% as.numeric() %>%
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% as.numeric() %>%
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>%
#                     parse_number(),
#                   "byhour_alpha_pl") %>%
#           mutate(time_window_id = row_number())-> predicted_windspeed_byhour1
#         
#         timeseries_byhour_all %>%
#           left_join(predicted_windspeed_byhour1, by="time_window_id") %>%
#           mutate(month = date_time %>%
#                    lubridate::month(label = TRUE)) -> data_for_momm_byhour
#         
#         data_for_momm_byhour %>%
#           select(contains(paste0("ws_pl_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
#           pull() %>%
#           mean(na.rm = T) -> simple_mean_byhour
#         vector_mean_pl <- c(vector_mean_pl, simple_mean_byhour)
#         
#         get_tab_alldata_power_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
#         get_method_momm(tab_alldata_byhour) -> byhour_momm 
#         vector_momm_pl <- c(vector_momm_pl, byhour_momm)
#       }
#       
#       
#       byhour_momm_vector_pl = tibble("Law" = "power",
#                                      "Height [M]" = new_heights,
#                                      "Windspeed [m/s]" = vector_mean_pl,
#                                      "MoMM [m/s]" = vector_momm_pl)
#       
#       
#       winddata_mean_download_tsv_2_comb %>%
#         select(-contains("WD")) %>%
#         mutate(hour = date_time %>% hour()) -> timeseries_byhour
#       
#       timeseries_byhour %>%
#         left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all
#       
#       
#       
#       
#       
#       vector_mean_ll = c()
#       vector_momm_ll = c()
#       new_heights->target_heights
#       for(i in 1:length(target_heights)){
#         
#         target_heights[i] %>%
#           as.numeric() %>%
#           map_dfc(add_col_to_df_log_law,
#                   timeseries_byhour_all,
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb),
#                   target_heights[i] %>% 
#                     lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                     parse_number(),
#                   "byhour_z0_ll") %>%
#           mutate(time_window_id = row_number())-> predicted_windspeed_byhour
#         
#         timeseries_byhour_all %>%
#           left_join(predicted_windspeed_byhour, by="time_window_id") %>%
#           mutate(month = date_time %>%
#                    lubridate::month(label = TRUE)) -> data_for_momm_byhour
#         
#         data_for_momm_byhour %>%
#           select(contains(paste0("ws_ll_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
#           pull() %>%
#           mean(na.rm = T) -> simple_mean_byhour
#         vector_mean_ll <- c(vector_mean_ll, simple_mean_byhour)
#         
#         get_tab_alldata_log_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
#         get_method_momm(tab_alldata_byhour) -> byhour_momm 
#         vector_momm_ll <- c(vector_momm_ll, byhour_momm)
#       }
#       
#       
#       
#       byhour_momm_vector_ll = tibble("Law" = "log",
#                                      "Height [M]" = new_heights,
#                                      "Windspeed [m/s]" = vector_mean_ll,
#                                      "MoMM [m/s]" = vector_momm_ll)
#       
#       
#       # req(byhour_master()) -> byhour_master
#       # byhour_master %>% 
#       #   create_value_box_ws(input.select_height ) -> df1
#       
#       rbind(byhour_momm_vector_pl, byhour_momm_vector_ll) -> byhour_momm_tibble
#       
#       
#     }
#     byhour_momm_comb<-byhour_momm_comb_fun()
#     
#     
#     ################################ BY Month Hour Reactives #################################
#     windsensor_filter_input_comb_fun <- function(){
#       
#       #print("windsensor_filter_input")
#       data_from_cron_all_comb$winddata_mean0 %>%
#         colnames() %>%
#         get_ws_for_all_ht() -> filesensors
#       comb_sel <- combination_ex
#       comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
#       
#       filesensors %>% 
#         enframe() %>% 
#         mutate(dig = value %>% parse_number() %>% round(4)) %>% 
#         filter(dig %in% hts) %>% 
#         mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
#         filter(l3 == F) %>% 
#         pull(value)
#     }
#     windsensor_filter_input_comb <- windsensor_filter_input_comb_fun()
#     
#     winddata_mean_by_month_hour_comb_fun <- function(){
#       #print("winddata_mean_by_month_hour")
#       data_from_cron_all_comb$winddata_mean %>% 
#         mutate(hour = date_time %>% hour()) %>% 
#         mutate(month = date_time %>% 
#                  lubridate::month(label=TRUE)) %>% 
#         dplyr::select(-c(date_time,time_window_id)) %>% 
#         group_by(month,hour) %>% 
#         summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
#         ungroup() %>% 
#         mutate(time_window_id = row_number())
#     }
#     winddata_mean_by_month_hour_comb<-winddata_mean_by_month_hour_comb_fun()
#     
#     ws_by_month_hour_comb_fun <- function(){
#       #print("ws_by_month_hour")
#       input.windspeed_threshold <- 0
#       winddata_mean_by_month_hour_comb %>% 
#         mutate(across(c(windsensor_filter_input_comb), custom_replace_na_function, input.windspeed_threshold)) %>% 
#         drop_na() %>%
#         pivot_longer(-c(ts,hour,month,time_window_id), 
#                      names_to = "sensor", 
#                      values_to = "ws") %>% 
#         separate(sensor, 
#                  into = c("c1","ht","stat","m","s"), 
#                  sep = "_", 
#                  convert = TRUE) %>%
#         dplyr::select(-c(c1,stat,m,s)) %>%
#         filter(ws > 0) %>%
#         mutate(x = log(ht),
#                yp = log(ws))
#     }
#     ws_by_month_hour_comb<-ws_by_month_hour_comb_fun()
#     
#     by_month_hour_models_pl_comb_fun <- function(){
#       #print("by_month_hour_models_pl_comb")
#       ws_by_month_hour_comb %>% 
#         plyr::dlply("time_window_id", function(df) lm(yp ~ x, data = df, na.action=na.omit))
#     }
#     by_month_hour_models_pl_comb<-by_month_hour_models_pl_comb_fun()
#     
#     by_month_hour_models_ll_comb_fun <- function(){
#       #print("by_month_hour_models_ll_comb")
#       ws_by_month_hour_comb %>% 
#         plyr::dlply("time_window_id", 
#                     function(df) lm(ws ~ x, data = df, na.action=na.omit))
#     }
#     by_month_hour_models_ll_comb<-by_month_hour_models_ll_comb_fun()
#     
#     by_month_hour_alpha_pl_comb_fun <- function(){
#       #print("by_month_hour_alpha_pl_comb")
#       plyr::ldply(by_month_hour_models_pl_comb, coef) %>% 
#         select(time_window_id, x)
#       #pull(x)
#     }
#     by_month_hour_alpha_pl_comb<-by_month_hour_alpha_pl_comb_fun()
#     
#     
#     by_month_hour_slope_ll_comb_fun <- function(){
#       #print("by_month_hour_slope_ll_comb")
#       plyr::ldply(by_month_hour_models_ll_comb, coef) %>% pull(x) 
#       
#     }
#     by_month_hour_slope_ll_comb<-by_month_hour_slope_ll_comb_fun()
#     
#     by_month_hour_intercept_ll_comb_fun <- function(){
#       #print("by_month_hour_intercept_ll_comb")
#       plyr::ldply(by_month_hour_models_ll_comb, coef) %>% pull("(Intercept)") 
#       
#     }
#     by_month_hour_intercept_ll_comb<-by_month_hour_intercept_ll_comb_fun()
#     
#     by_month_hour_z0_ll_comb_fun <- function(){
#       #print("by_month_hour_z0_ll_comb")
#       exp(-(by_month_hour_intercept_ll_comb/by_month_hour_slope_ll_comb))
#     }
#     by_month_hour_z0_ll_comb<-by_month_hour_z0_ll_comb_fun()
#     
#     
#     by_month_hour_alpha_z0_comb_fun <- function(){
#       #print("by_month_hour_alpha_z0_comb")
#       # input$alpha %>% as.numeric() -> input.alpha
#       # input$z0 %>% as.numeric() -> input.z0
#       
#       tibble(by_month_hour_alpha_pl = by_month_hour_alpha_pl_comb$x,
#              by_month_hour_z0_ll = by_month_hour_z0_ll_comb,
#              by_month_hour_slope_ll = by_month_hour_slope_ll_comb) %>% 
#         mutate(
#           by_month_hour_alpha_pl_capped = case_when(
#             by_month_hour_alpha_pl < input.alpha[1] ~ input.alpha[1],
#             by_month_hour_alpha_pl > input.alpha[2] ~ input.alpha[2],
#             TRUE ~ by_month_hour_alpha_pl
#           ),
#           by_month_hour_z0_ll_capped = case_when(
#             by_month_hour_z0_ll < input.z0[1] ~ input.z0[1],
#             by_month_hour_z0_ll > input.z0[2] ~ input.z0[2],
#             TRUE ~ by_month_hour_z0_ll
#           ),
#           time_window_id = by_month_hour_alpha_pl_comb$time_window_id
#         ) 
#     }
#     by_month_hour_alpha_z0<-by_month_hour_alpha_z0_comb_fun()
#     
#     winddata_mean_by_month_hour_comb_fun <- function(){
#       #print("winddata_mean_by_month_hour")
#       data_from_cron_all_comb$winddata_mean %>% 
#         mutate(hour = date_time %>% hour()) %>% 
#         mutate(month = date_time %>% 
#                  lubridate::month(label=TRUE)) %>% 
#         dplyr::select(-c(date_time,time_window_id)) %>% 
#         group_by(month,hour) %>% 
#         summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
#         ungroup() %>% 
#         mutate(time_window_id = row_number())
#     }
#     winddata_mean_by_month_hour_comb<-winddata_mean_by_month_hour_comb_fun()
#     
#     by_month_hour_winddata_mean_az_comb_fun <- function(){
#       #print("by_month_hour_winddata_mean_az_comb")
#       winddata_mean_by_month_hour_comb %>% 
#         left_join(by_month_hour_alpha_z0, 
#                   by = "time_window_id")
#     }
#     by_month_hour_winddata_mean_az_comb<-by_month_hour_winddata_mean_az_comb_fun()
#     
#     bymonth_hour_ts_predicted_power_law_for_extrapolation_fun <- function(){
#       #print("bymonth_hour_ts_predicted_power_law")
#       new_heights %>% 
#         map_dfc(predict_monthhour_ws, data_from_cron_all_comb$winddata_mean0,  by_month_hour_winddata_mean_az_comb %>% 
#                   dplyr::select(month, hour, by_month_hour_alpha_pl_capped), optimal_heights_rec_comb) -> mhdf
#       
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         bind_cols(mhdf)
#       
#     }
#     bymonth_hour_ts_predicted_power_law_for_extrapolation<-bymonth_hour_ts_predicted_power_law_for_extrapolation_fun()
#     
#     create_summary_ts(bymonth_hour_ts_predicted_power_law_for_extrapolation %>%
#                         rename(ts = date_time)) %>% 
#       mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) -> summary_monthhour
#     
#     summary_monthhour$name %>% 
#       map_dfc(momm_calculation, bymonth_hour_ts_predicted_power_law_for_extrapolation) %>% 
#       pivot_longer(tidyselect::everything()) %>% 
#       rename(momm = value) -> mommmonth_hour
#     
#     summary_monthhour %>% 
#       left_join(mommmonth_hour) %>% 
#       mutate(Method = "Month Hour") %>% 
#       mutate(`Height [M]` = name %>% parse_number()) %>% 
#       dplyr::select(-name) %>% 
#       rename(Law = rowname,
#              `MoMM [m/s]` = momm,
#              `Windspeed [m/s]` = mean_ws) %>% 
#       dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_monthhour_table
#     
#     by_month_hour_predicted_power_law_fun <- function(){
#       print("by_month_hour_predicted_power_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df, 
#                 by_month_hour_winddata_mean_az_comb, 
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "by_month_hour_alpha_pl") %>% 
#         mutate(time_window_id = row_number()) 
#     }
#     by_month_hour_predicted_power_law <- by_month_hour_predicted_power_law_fun()
#     
#     by_month_hour_predicted_log_law_fun <- function(){
#       print("by_month_hour_predicted_log_law")
#       
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 by_month_hour_winddata_mean_az_comb %>% ungroup(),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "by_month_hour_z0_ll") %>% 
#         mutate(time_window_id = row_number())
#     }
#     by_month_hour_predicted_log_law <- by_month_hour_predicted_log_law_fun()
#     
#     by_month_hour_master_fun <- function(){
#       print("by_month_hour_master")
#       by_month_hour_winddata_mean_az_comb %>% 
#         left_join(left_join(by_month_hour_predicted_power_law,
#                             by_month_hour_predicted_log_law)) -> extract 
#       
#       extract %>%
#         select(all_of(starts_with(windsensor_filter_input_comb))) %>% max(na.rm = T) %>% floor()-> max_limit_windspeed_thres
#       max_val_slider <- max_limit_windspeed_thres
#       
#       return(extract)
#     }
#     by_month_hour_master <- by_month_hour_master_fun()
#     
#     # by hour download plots reactives ============
#     diurnal_master_plot_fun <- function(){
#       print("diurnal_master_plot")
#       max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table
#       byhour_master %>% 
#         create_diurnal_master(max_height_sensor_name_optimal_table) -> diurnal_master
#       diurnal_master %>% 
#         create_diurnal_plot(client_mast_name_rec,"ByHour Diurnal Plot")
#     }
#     diurnal_master_plot <- diurnal_master_plot_fun()
#     
#     powerlaw_exponent_fun <- function(){
#       
#       create_power_law_exponent_vs_hour(byhour_winddata_mean_az_comb, 
#                                         by_month_hour_winddata_mean_az_comb,client_mast_name_rec,
#                                         "Wind Shear Profile")
#     }
#     powerlaw_exponent <- powerlaw_exponent_fun()
#     
#     hour_threshold_rec_fun <- function(){
#       print("hour threshold")
#       data_from_cron_all_comb$winddata_mean0 %>% 
#         colnames() -> wscols 
#       print(1)
#       wscols %>% 
#         enframe() %>% 
#         filter(value %in% windsensor_input_comb) -> check_data 
#       print(2)  
#       if(nrow(check_data) == length(windsensor_input_comb)){
#         
#         data_from_cron_all_comb$winddata_mean0  -> df
#         
#         if(input.drop_na_check == T){
#           df %>% 
#             drop_na(-c(contains("wd"))) -> df
#         } 
#         
#         df %>%
#           get_hour_threshold_table(windsensor_input_comb) -> hour_threshold_table 
#         
#         hour_threshold_table %>% 
#           get_hour_threshold(0) %>% as.vector() 
#       } else {
#         NA
#       }
#     }
#     hour_threshold_rec <- hour_threshold_rec_fun()
#     
#     winddata_mean_byhour_fun <- function(){
#       print("winddata_mean_byhour")
#       winddata_mean %>% 
#         select(-contains("WD")) %>% 
#         mutate(hour = date_time %>% hour()) %>% 
#         dplyr::select(-c(date_time,time_window_id)) %>% 
#         group_by(hour) %>% 
#         summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
#         mutate(time_window_id = row_number()) 
#       
#     }
#     winddata_mean_byhour <- winddata_mean_byhour_fun()
#     
#     ws_byhour_fun <- function(){
#       print("ws_byhour")
#       winddata_mean_byhour %>% 
#         pivot_longer(-c(ts,hour,time_window_id), 
#                      names_to = "sensor", 
#                      values_to = "ws") %>% 
#         separate(sensor, 
#                  into = c("c1","ht","stat","m","s"), 
#                  sep = "_", 
#                  convert = TRUE) %>%
#         dplyr::select(-c(c1,stat,m,s)) %>% 
#         filter(ws > 0) %>%
#         mutate(x = log(ht),
#                yp = log(ws)) 
#     }
#     ws_byhour <- ws_byhour_fun()
#     
#     byhour_predicted_power_law_ml_fun <- function(){
#       print("byhour_predicted_power_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df, 
#                 byhour_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "byhour_alpha_pl_capped") %>% 
#         mutate(time_window_id = row_number())
#     }
#     byhour_predicted_power_law_ml <- byhour_predicted_power_law_ml_fun()
#     
#     byhour_predicted_power_law_transposed_ml_fun <- function(){
#       print("byhour_predicted_power_law_transposed_ml")
#       byhour_predicted_power_law_ml %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     byhour_predicted_power_law_transposed_ml <- byhour_predicted_power_law_transposed_ml_fun()
#     
#     byhour_predicted_log_law_ml_fun <- function(){
#       print("byhour_predicted_log_law_ml")
#       heights_rec %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 byhour_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "byhour_z0_ll_capped") %>% 
#         mutate(time_window_id = row_number()) 
#     }
#     byhour_predicted_log_law_ml <- byhour_predicted_log_law_ml_fun()
#     
#     byhour_predicted_log_law_transposed_ml_fun <- function(){
#       print("byhour_predicted_log_law_transposed_ml")
#       byhour_predicted_log_law_ml %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     byhour_predicted_log_law_transposed_ml <- byhour_predicted_log_law_transposed_ml_fun()
#     
#     
#     byhour_predicted_transposed_ml_fun <- function(){
#       print("byhour_predicted_transposed_ml")
#       byhour_predicted_power_law_transposed_ml %>% 
#         left_join(byhour_predicted_log_law_transposed_ml, 
#                   by = c("height", "time_window_id")) %>% 
#         select(height,time_window_id, 
#                predicted_wind_speeds_pl,
#                predicted_wind_speeds_ll) %>% 
#         pivot_longer(-c("height","time_window_id"),
#                      names_to = "law",
#                      values_to = "ws")
#     }
#     byhour_predicted_transposed_ml <- byhour_predicted_transposed_ml_fun()
#     
#     byhour_predicted_log_law_fun <- function(){
#       print("byhour_predicted_log_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df_log_law, 
#                 byhour_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "byhour_z0_ll") %>% 
#         mutate(time_window_id = row_number())
#     }
#     byhour_predicted_log_law <- byhour_predicted_log_law_fun()
#     
#     
#     byhour_predicted_power_law_fun <- function(){
#       print("byhour_predicted_power_law")
#       new_heights %>% 
#         map_dfc(add_col_to_df, 
#                 byhour_winddata_mean_az_comb,
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb),
#                 new_heights %>% 
#                   lookup_sensor_colname(optimal_heights_rec_comb) %>% 
#                   parse_number(),
#                 "byhour_alpha_pl") %>% 
#         mutate(time_window_id = row_number())
#     }
#     byhour_predicted_power_law <- byhour_predicted_power_law_fun()
#     
#     byhour_predicted_power_law_transposed_fun <- function(){
#       print("byhour_predicted_power_law_transposed")
#       byhour_predicted_power_law %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_pl") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number())
#     }
#     byhour_predicted_power_law_transposed <- byhour_predicted_power_law_transposed_fun()
#     
#     byhour_predicted_log_law_transposed_fun <- function(){
#       print("byhour_predicted_log_law_transposed")
#       byhour_predicted_log_law %>% 
#         pivot_longer(-time_window_id,
#                      names_to = "synthetic_sensors", 
#                      values_to = "predicted_wind_speeds_ll") %>% 
#         mutate(height = synthetic_sensors %>% 
#                  parse_number()) 
#     }
#     byhour_predicted_log_law_transposed <- byhour_predicted_log_law_transposed_fun()
#     
#     byhour_predicted_transposed_fun <- function(){
#       print("byhour_predicted_transposed")
#       byhour_predicted_power_law_transposed %>% 
#         left_join(byhour_predicted_log_law_transposed, 
#                   by = c("height", "time_window_id")) %>% 
#         select(height,time_window_id, 
#                predicted_wind_speeds_pl,
#                predicted_wind_speeds_ll) %>% 
#         pivot_longer(-c("height","time_window_id"),
#                      names_to = "law",
#                      values_to = "ws") 
#     }
#     byhour_predicted_transposed <- byhour_predicted_transposed_fun()
#     
#     
#     
#     
#     byhour_predicted_transposed_filtered_plot_fun <- function() {
#       byhour_predicted_transposed %>% 
#         left_join(ws_byhour %>% 
#                     select(hour,time_window_id) %>% 
#                     unique(),
#                   by = "time_window_id") %>% 
#         mutate(law = law %>% 
#                  factor() %>% 
#                  fct_recode("Power Law" = "predicted_wind_speeds_pl",
#                             "Log Law" = "predicted_wind_speeds_ll"))
#       
#     }
#     byhour_predicted_transposed_filtered_plot <- byhour_predicted_transposed_filtered_plot_fun()
#     
#     byhour_predicted_transposed_filtered_ml_plot_fun <- function(){
#       byhour_predicted_transposed_ml %>% 
#         left_join(ws_byhour %>% 
#                     select(hour,time_window_id) %>% 
#                     unique(),
#                   by = "time_window_id") %>% 
#         mutate(law = law %>% 
#                  factor() %>% 
#                  fct_recode("Power Law" = "predicted_wind_speeds_pl",
#                             "Log Law" = "predicted_wind_speeds_ll"))  
#     }
#     byhour_predicted_transposed_filtered_ml_plot <- byhour_predicted_transposed_filtered_ml_plot_fun()
#     
#     plot_all_hour_funcX <- function() {
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }       
#       
#       hour_threshold <- hour_threshold_rec
#       
#       plotsx <- c()
#       
#       i <- 1
#       for (h in hour_threshold){
#         plotsx[[i]] <- local({
#           byhour_predicted_transposed_filtered_plot %>%
#             mutate(hour = hour %>% factor()) %>%
#             filter(hour %in% h) -> byhour_predicted_transposed_filtered
#           byhour_predicted_transposed_filtered_ml_plot %>%
#             mutate(hour = hour %>% factor()) %>%
#             filter(hour %in% h) -> byhour_predicted_transposed_ml_filtered
#           
#           ws_byhour %>%
#             filter(hour %in% h) %>%
#             mutate(hour = hour %>% factor()) %>%
#             create_byhour_plot(byhour_predicted_transposed_filtered,
#                                byhour_predicted_transposed_ml_filtered,
#                                heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
#                                new_height,client_mast_name_rec,"ByHour Plots")  
#           
#         })
#         
#         i <- i + 1 
#         
#       }
#       return(plotsx)
#       
#     }
#     
#     
#     plot_all_hour_funcY <- function() { 
#       if(is.na(new_heights)){
#         new_height <- 0
#       }else{
#         new_height <- new_heights
#       }    
#       plotsy <- c()
#       plotsy[[1]] <- local({
#         
#         ws_byhour %>%
#           mutate(hour = hour %>% factor()) %>% 
#           create_byhour_plot(byhour_predicted_transposed_filtered_plot,
#                              byhour_predicted_transposed_filtered_ml_plot,
#                              heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
#                              new_height,client_mast_name_rec,"ByHour Plots") 
#       })
#       
#       
#       return(plotsy)
#       
#     }
#     grid_plot_all_hour_funcX <- function() { 
#       hour_threshold <- hour_threshold_rec
#       plotsx <- c()
#       i <- 1
#       for (h in hour_threshold){
#         plotsx[[i]] <- local({
#           ts_master_comb  %>% 
#             create_grid_plot_selected_byhour_max_ht(input.bin_frequency_byhour,
#                                                     input.alpha,
#                                                     h,
#                                                     max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByHour Distribution Plots") 
#         })
#         
#         i <- i + 1 
#         
#       }
#       return(plotsx)
#       
#     }
#     
#     grid_plot_all_hour_funcY <- function() { 
#       hour_threshold <- hour_threshold_rec
#       plotsy <- c()
#       plotsy[[1]] <- local({ts_master_comb  %>%
#           create_grid_plot_selected_byhour_max_ht(input.bin_frequency_byhour,
#                                                   input.alpha,
#                                                   hour_threshold,
#                                                   max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByHour Distribution Plots")
#       })
#       
#       return(plotsy)
#       
#     }
#     
#     
#     dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb]))
#     
#     tryCatch({
#       hour_diurnal_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Diurnal-Shear-Plot.png")
#       ggsave(hour_diurnal_plot_location,plot = diurnal_master_plot + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(hour_diurnal_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(hour_diurnal_plot_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       hour_diurnal_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Diurnal-Shear-Plot.png")
#       ggsave(hour_diurnal_plot_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     
#     tryCatch({
#       hour_shear_profile_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Monthly-Diurnal-Profiles.png")
#       ggsave(hour_shear_profile_location,plot = powerlaw_exponent + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(hour_shear_profile_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(hour_shear_profile_location)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       hour_shear_profile_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Monthly-Diurnal-Profiles.png")
#       ggsave(hour_shear_profile_location, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     
#     tryCatch({
#       print("Hour (All Data)")
#       HourplotsX <- plot_all_hour_funcX()
#       HourplotsY <- plot_all_hour_funcY()
#       hour_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Shear-Profile-Plots.png")
#       ggsave(hour_location1, plot = HourplotsY[[1]] + add_theme_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(hour_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(hour_location1)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       hour_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Shear-Profile-Plots.png")
#       ggsave(hour_location1, plot = no_data_plot(),
#              width = 20,height = 10,units = "in",dpi = 100)
#     })
#     tryCatch({
#       print("Grid Hour (All Data)")
#       GridHourplotsX <- grid_plot_all_hour_funcX()
#       GridHourplotsY <- grid_plot_all_hour_funcY()
#       
#       hour_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Distribution-Plots.png")
#       ggsave(hour_location2, plot = GridHourplotsY[[1]] + add_theme_plot,
#              width = 30,height = 20,units = "in",dpi = 200)
#       add_logo(hour_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(hour_location2)
#     },error = function(e){
#       cat("ERROR :",conditionMessage(e), "\n")
#       hour_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Distribution-Plots.png")
#       ggsave(hour_location2, plot = no_data_plot(),
#              width = 30,height = 20,units = "in",dpi = 200)  
#     })
#     
#     ############################### Merging the Data into Single Dataframe ########################################################################
#     
#     
#     const_momm_comb %>% 
#       mutate(Method = "Constant") -> final_constant_table
#     
#     bymonth_momm_comb %>%
#       mutate(Method = "Month") -> final_month_table
#     
#     bydirection_momm_comb %>%
#       mutate(Method = "Direction") %>%
#       filter(Law == "power") -> final_direction_table
#     
#     byhour_momm_comb %>%
#       mutate(Method = "Hour") -> final_hour_table
#     
#     bind_rows(final_ts_table,
#               final_constant_table,
#               final_month_table,
#               final_hour_table,
#               final_monthhour_table,
#               final_direction_table) -> new_master_tab
#     
#     new_master_tab %>% 
#       mutate(Combination = all_combinations_list[i_comb])  -> comb_tibble
#     bind_rows(all_comb_extrapolation_temp, comb_tibble) -> all_comb_extrapolation_temp
#     
#     all_comb_extrapolation_temp -> all_comb_extrapolation_comb
#     
#     ############### REPORT TABLES DATA ###############################
#     
#     # by constant report table ==============
#     
#     constant_master_comb %>% 
#       dplyr::select(c("constant_alpha_pl","constant_z0_ll")) %>% 
#       mutate(constant_alpha_pl = constant_alpha_pl %>% round(4)%>% format(nsmall = 3)) %>%
#       mutate(constant_z0_ll= constant_z0_ll %>%  round(4)%>% format(nsmall = 4)) %>% 
#       rename("Power Law Shear Alpha" = constant_alpha_pl ,
#              "z0 [m]" = constant_z0_ll) %>% 
#       mutate(Combination = all_combinations_list[i_comb]) -> constant_report_temp
#     
#     bind_rows(constant_report, constant_report_temp) -> constant_report
#     
#     
#     #by month report ======
#     bymonth_master_comb %>% 
#       dplyr::select(c("month","bymonth_alpha_pl_capped","bymonth_z0_ll_capped")) %>% 
#       mutate(bymonth_alpha_pl_capped = bymonth_alpha_pl_capped %>% round(4)%>% format(nsmall = 3)) %>%
#       mutate(bymonth_z0_ll_capped= bymonth_z0_ll_capped %>%  round(4)%>% format(nsmall = 4)) %>% 
#       rename("Month" = month,
#              "Power Law Shear Alpha" = bymonth_alpha_pl_capped,
#              "z0 [m]" = bymonth_z0_ll_capped) %>% 
#       mutate(Combination = all_combinations_list[i_comb]) -> bymonth_report_temp
#     
#     bind_rows(bymonth_report, bymonth_report_temp) -> bymonth_report
#     
#     #by hour report table ========
#     
#     byhour_master %>% 
#       dplyr::select(c("hour","byhour_alpha_pl_capped","byhour_z0_ll_capped")) %>% 
#       dplyr::mutate(byhour_alpha_pl_capped = byhour_alpha_pl_capped %>% round(4)%>% format(nsmall = 3)) %>%
#       dplyr::mutate(byhour_z0_ll_capped = byhour_z0_ll_capped %>%  round(4) %>% format(nsmall = 3)) %>% 
#       rename("Hour" = hour,
#              "Power Law Shear Alpha" = byhour_alpha_pl_capped,
#              "z0 [m]" = byhour_z0_ll_capped) %>% 
#       mutate(Combination = all_combinations_list[i_comb]) -> byhour_report_temp
#     
#     bind_rows(byhour_report, byhour_report_temp) -> byhour_report
#     # by direction table ============
#     create_table_direction_vs_power_law_exponent(bydirection_master)  %>% 
#       mutate(Combination = all_combinations_list[i_comb]) -> powerlawtable_report_temp
#     
#     bind_rows(powerlawtable_report, powerlawtable_report_temp) -> powerlawtable_report
#     # by month hour table ============
#     
#     by_month_hour_master %>% 
#       create_alpha_z0_master() -> alpha_z0_master
#     
#     alpha_z0_master %>%
#       create_matrix_alpha_filtered_report(month_threshold_rec,hour_threshold_rec)  %>% 
#       mutate(Combination = all_combinations_list[i_comb]) -> matrix_alpha_filtered_report
#     
#     bind_rows(bymonth_hour_report, matrix_alpha_filtered_report) -> bymonth_hour_report
#     
#     
#     
#     client_mast_name_rec %>%
#       str_replace_all(" - ","_") %>%
#       str_replace_all("-","_") %>%
#       str_replace_all(" ","_") %>% 
#       str_split("_") %>% unlist() -> systems_name
#     loc <- systems_name %>% str_detect("Exported") %>% which()
#     if(is_empty(loc)){
#       systems_name %>% glue_collapse(sep = " ") -> systems_name
#     } else {
#       systems_name[1:loc-1] %>% glue_collapse(sep = " ") -> systems_name  
#     }
#     
#     ########################## TABLES (EXCEL SHEETS) ###########################
#     dir.create(paste0(session.token,"/Shear Analysis/03 Tables/",all_combinations_list[i_comb]))
#     
#     table_name_style <- createStyle(
#       fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
#       textDecoration = "bold", wrapText = T
#     )
#     table_header_style <- createStyle(
#       textDecoration = "bold", fontSize = 12, fontColour = "#FFFFFF",
#       halign = "center", wrapText = T, fgFill = "#3c1759",valign = "center"
#     )
#     
#     table_data_style <- createStyle(
#       fontSize = 12, fontColour = "black",
#       halign = "center", wrapText = T,valign = "center"
#     )
#     
#     bydirection_master_checked_fun <- function(){
#       print("bydirection_master_checked")
#       if(nrow(wdcheck)!=0){
#         bydirection_master
#       }else{
#         tibble(x="No WD sensor")
#       }
#     }
#     bydirection_master_checked <- bydirection_master_checked_fun()
#     
#     sum_selected_fun <- function(){
#       print("Selected Summary")
#       tryCatch({
#         
#         new_master_tab %>% 
#           dplyr::select(c("Law","Method")) %>% 
#           unique() %>% 
#           # slice(checkbox_data) %>% 
#           mutate(var = paste0(Law,"-",Method)) %>% pull(var) -> methods_selected
#         
#         new_master_tab %>% 
#           mutate(var = paste0(Law,"-",Method)) %>% 
#           filter(var %in% methods_selected) %>%
#           dplyr::select("Law","Method",`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`) %>% # -> a1
#           arrange(`Height [M]`) -> a1
#       },error=function(e) {
#         print("Selected Summary Failed")
#         cat("ERROR :",conditionMessage(e), "\n")
#         
#         
#       })
#     }
#     sum_selected <- sum_selected_fun()
#     
#     
#     withProgress(message = "Generating Tables. Please wait...", {
#       
#       print("report_plots_table_download")
#       
#       {
#         time_stamp_method <- ts_master_comb%>% select(date_time,ts_alpha_pl,ts_z0_ll) %>% mutate(ts_alpha_pl = round(ts_alpha_pl,4))
#         colnames(time_stamp_method) <- c("Date Time","Alpha","Z0")
#         wb <- createWorkbook("Summarized Workbook")
#         
#         addWorksheet(wb,'Configuration')
#         addWorksheet(wb,'Summary')
#         addWorksheet(wb,'Alpha Z0 Timestamp Method')
#         addWorksheet(wb,'Alpha Other Methods')
#         addWorksheet(wb,'Z0 Other Methods')
#         table_name_style <- createStyle(
#           fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
#           textDecoration = "bold", wrapText = T
#         )
#         table_header_style <- createStyle(
#           textDecoration = "bold", fontSize = 12, fontColour = "#FFFFFF",
#           halign = "center", wrapText = T, fgFill = "#3c1759"
#         )
#         
#         curr_row <- 4
#         curr_col <- 2
#         if (!is.null(time_stamp_method)) {
#           
#           mergeCells(wb, "Alpha Z0 Timestamp Method", curr_col:(curr_col+ncol(time_stamp_method)-1), curr_row)
#           writeData(wb, "Alpha Z0 Timestamp Method", 'Timeseries Alpha', startCol = curr_col,
#                     startRow = curr_row)
#           writeData(wb, "Alpha Z0 Timestamp Method", time_stamp_method, startCol = curr_col,
#                     startRow = curr_row + 2, headerStyle = table_header_style)
#           
#           curr_col <- curr_col + ncol(time_stamp_method) + 1
#           addStyle(wb,"Alpha Z0 Timestamp Method",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
#           setColWidths(wb,3, cols = 1:curr_col, widths = 11)
#           
#         }
#         
#         table_alpha <- list()
#         
#         table_alpha[['constant']] = constant_master_comb %>% select(constant_alpha_pl) %>% rename( Alpha = constant_alpha_pl)%>% mutate_if(is.numeric, round, digits=4)
#         table_alpha[['month']] = bymonth_master_comb %>% select(month , bymonth_alpha_pl) %>% rename (Alpha = bymonth_alpha_pl,Month = month) %>% mutate_if(is.numeric, round, digits=4)
#         table_alpha[['hour']] = byhour_master %>% select(hour,byhour_alpha_pl) %>% rename(Alpha = byhour_alpha_pl,Hour = hour) %>% mutate_if(is.numeric, round, digits=4)
#         table_alpha[['direction']] = bydirection_master_checked %>% na.omit() %>% select(direction,bydirection_alpha_pl)%>% rename(Alpha = bydirection_alpha_pl,Direction = direction) %>% mutate_if(is.numeric, round, digits=4)
#         table_alpha[['month hour']] = by_month_hour_master %>% select(month,hour,by_month_hour_alpha_pl) %>% rename(Alpha = by_month_hour_alpha_pl,Hour = hour,Month = month)%>% pivot_wider(names_from = Month,values_from = Alpha) %>% mutate_if(is.numeric, round, digits=4)
#         for (i in seq_along(table_alpha)) {
#           if (is.null(table_alpha[[i]])) {
#             print("Not printing a table since it's NULL")
#           }
#           else {
#             mergeCells(wb, "Alpha Other Methods", curr_col:(curr_col+ncol(table_alpha[[i]])-1), curr_row)
#             writeData(wb, "Alpha Other Methods", toupper(names(table_alpha)[i]), startCol = curr_col,
#                       startRow = curr_row)
#             writeData(wb, "Alpha Other Methods", table_alpha[[i]], startCol = curr_col,
#                       startRow = curr_row + 2, headerStyle = table_header_style)
#             
#             
#             curr_col <- curr_col + ncol(table_alpha[[i]]) + 1
#           }
#         }
#         
#         addStyle(wb,"Alpha Other Methods",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
#         setColWidths(wb,4, cols = 1:curr_col, widths = 11)
#         
#         
#         
#         config <- configutation_selected %>% rename(`Parameters:` = Param)
#         
#         
#         curr_row <- 4
#         curr_col <- 2
#         if (!is.null(config)) {
#           
#           mergeCells(wb, "Configuration", curr_col:(curr_col+ncol(config)-1), curr_row)
#           writeData(wb, "Configuration", 'Configuration', startCol = curr_col,
#                     startRow = curr_row)
#           writeData(wb, "Configuration", config, startCol = curr_col,
#                     startRow = curr_row + 2, headerStyle = table_header_style)
#           
#           curr_col <- curr_col + ncol(config) + 1
#           addStyle(wb,"Configuration",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
#           setColWidths(wb,1, cols = 1:curr_col, widths = 11)
#           
#         }
#         
#         curr_row <- 4
#         curr_col <- 2
#         
#         table_z0 <- list()
#         
#         
#         table_z0[['constant']] = constant_master_comb %>% select(constant_z0_ll) %>% rename( Z0 = constant_z0_ll)
#         table_z0[['month']] = bymonth_master_comb %>% select(month , bymonth_z0_ll) %>% rename (Z0 = bymonth_z0_ll,Month = month)
#         table_z0[['hour']] = byhour_master %>% select(hour,byhour_z0_ll ) %>% rename(Z0 = byhour_z0_ll ,Hour = hour)
#         table_z0[['direction']] = bydirection_master_checked %>% na.omit() %>% select(direction,bydirection_z0_ll )%>% rename(Z0 = bydirection_z0_ll,Direction = direction)
#         table_z0[['month hour']] = by_month_hour_master %>% select(month,hour,by_month_hour_z0_ll) %>% rename(Z0 = by_month_hour_z0_ll,Hour = hour,Month = month)%>% pivot_wider(names_from = Month,values_from = Z0)
#         
#         
#         for (i in seq_along(table_z0)) {
#           if (is.null(table_z0[[i]])) {
#             print("Not printing a table since it's NULL")
#           }
#           else {
#             mergeCells(wb, "Z0 Other Methods", curr_col:(curr_col+ncol(table_z0[[i]])-1), curr_row)
#             writeData(wb, "Z0 Other Methods", toupper(names(table_z0)[i]), startCol = curr_col,
#                       startRow = curr_row)
#             writeData(wb, "Z0 Other Methods", table_z0[[i]], startCol = curr_col,
#                       startRow = curr_row + 2, headerStyle = table_header_style)
#             
#             curr_col <- curr_col + ncol(table_z0[[i]]) + 1
#           }
#         }
#         
#         addStyle(wb,"Z0 Other Methods",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
#         setColWidths(wb,5, cols = 1:curr_col, widths = 11)
#         
#         curr_row <- 4
#         curr_col <- 2
#         
#         summary_table <- list()
#         
#         summary_table[['Summary']] <- new_master_tab %>% select(Law,Method,`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`)%>% rename(`Height [m]` = `Height [M]`,`Mean Wind Speed [m/s]` = `Windspeed [m/s]`) %>% arrange(`Height [m]`) %>% mutate_if(is.numeric,round,4)
#         
#         summary_table[['Selected Summary']] <- sum_selected %>% mutate_if(is.numeric,round,4) %>% rename(`Height [m]` = `Height [M]`,`Mean Wind Speed [m/s]` = `Windspeed [m/s]`)
#         for (i in seq_along(summary_table)) {
#           if (is.null(summary_table[[i]])) {
#             print("Not printing a table since it's NULL")
#           }
#           else {
#             mergeCells(wb, "Summary", curr_col:(curr_col+ncol(summary_table[[i]])-1), curr_row)
#             writeData(wb, "Summary", toupper(names(summary_table)[i]), startCol = curr_col,
#                       startRow = curr_row)
#             writeData(wb, "Summary", summary_table[[i]], startCol = curr_col,
#                       startRow = curr_row + 2, headerStyle = table_header_style)
#             
#             
#             curr_col <- curr_col + ncol(summary_table[[i]]) + 1
#           }
#         }
#         new_heights -> target_heights
#         length(target_heights)->row_size
#         print("Line #8200")
#         addStyle(wb,"Summary",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
#         addStyle(wb,"Summary",table_data_style,((curr_row+3):(row_size*20)) ,1:(curr_col-2), gridExpand = T)
#         setColWidths(wb,2, cols = 1:curr_col, widths = "18")
#         saveWorkbook(wb, file = paste0(session.token,"/Shear Analysis/03 Tables/",all_combinations_list[i_comb],"/",systems_name,"-Shear-Summary-Alpha-Z0.xlsx"),
#                      overwrite = TRUE)
#       }
#       
#       ts_master_comb %>%
#         select(-(c('time_window_id.x','ts_slope_ll','time_window_id.y','ts','ts_u_star','time_window_id','ts_alpha_pl','ts_z0_ll'))) %>%
#         rename(Alpha = ts_alpha_pl_capped,Z0 = ts_z0_ll_capped, `Date/Time` = date_time) %>%
#         mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
#         mutate(Alpha = Alpha %>%  round(4)) %>%
#         mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>% 
#         mutate(WD = WD %>%  round(1)) %>%
#         rename("WD[\u00b0]" = WD) %>% 
#         mutate_at( vars( starts_with("ws_") ), 
#                    funs( if_else( is.na(.), 0, .) ) )-> sheet1
#       
#       colnames(sheet1) <- gsub("_m_s"," [m/s]",colnames(sheet1))
#       
#       constant_master_comb %>%
#         select(-(c('ts','time_window_id','constant_slope_ll','constant_alpha_pl','constant_z0_ll'))) %>%
#         rename(Alpha = constant_alpha_pl_capped,Z0 = constant_z0_ll_capped) %>%
#         mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
#         mutate(Alpha = Alpha %>%  round(4)) %>%
#         mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>% 
#         mutate_at( vars( starts_with("ws_") ), 
#                    funs( if_else( is.na(.), 0, .) ) )-> sheet2
#       
#       colnames(sheet2) <- gsub("_m_s"," [m/s]",colnames(sheet2))
#       print("Line #8225")
#       bymonth_master_comb %>%
#         select(-(c('ts','time_window_id','bymonth_slope_ll','bymonth_alpha_pl','bymonth_z0_ll'))) %>%
#         rename(Alpha = bymonth_alpha_pl_capped, Z0 = bymonth_z0_ll_capped) %>%
#         mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
#         mutate(Alpha = Alpha %>%  round(4)) %>%
#         mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>% 
#         mutate_at( vars( starts_with("ws_") ), 
#                    funs( if_else( is.na(.), 0, .) ) )-> sheet3
#       
#       colnames(sheet3) <- gsub("_m_s"," [m/s]",colnames(sheet3))
#       
#       byhour_master%>%
#         select(-(c('ts','time_window_id','byhour_slope_ll','byhour_alpha_pl','byhour_z0_ll'))) %>%
#         rename(Alpha = byhour_alpha_pl_capped , Z0 = byhour_z0_ll_capped) %>%
#         mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
#         mutate(Alpha = Alpha %>%  round(4)) %>%
#         mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
#         mutate_at( vars( starts_with("ws_") ), 
#                    funs( if_else( is.na(.), 0, .) ) )-> sheet4
#       
#       colnames(sheet4) <- gsub("_m_s"," [m/s]",colnames(sheet4))
#       
#       by_month_hour_master %>%
#         select(-(c('ts','time_window_id','by_month_hour_slope_ll','by_month_hour_alpha_pl','by_month_hour_z0_ll'))) %>%
#         rename(Alpha = by_month_hour_alpha_pl_capped , Z0 = by_month_hour_z0_ll_capped) %>%
#         mutate_at(vars(starts_with('ws')),funs(round(.,3)))%>%
#         mutate(Alpha = Alpha %>%  round(4)) %>%
#         mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
#         mutate_at( vars( starts_with("ws_") ), 
#                    funs( if_else( is.na(.), 0, .) ) )-> sheet5
#       print("Line #8250")
#       colnames(sheet5) <- gsub("_m_s"," [m/s]",colnames(sheet5))
#       
#       bydirection_master_checked %>% 
#         select(-(c('ts','direction_id','bydirection_slope_ll','bydirection_alpha_pl','bydirection_z0_ll'))) %>%
#         rename(Alpha = bydirection_alpha_pl_capped , Z0 = bydirection_z0_ll_capped) %>%
#         mutate_at(vars(starts_with('ws')),funs(round(.,3)))%>%
#         mutate(Alpha = Alpha %>%  round(4)) %>%
#         mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
#         drop_na(direction) %>% 
#         mutate_at( vars( starts_with("ws_") ), 
#                    funs( if_else( is.na(.), 0, .) ) )-> sheet6
#       colnames(sheet6) <- gsub("_m_s"," [m/s]",colnames(sheet6))
#       
#       sheet6[!grepl("NA",sheet6$direction),] -> sheet6
#       
#       print("Line #8275")
#       wb <- createWorkbook(paste0("Summary Table"))
#       
#       headerStyle <- createStyle(fontSize = 12,
#                                  fontColour = "#FFFFFF",
#                                  halign = "center",
#                                  fgFill = "#361752",
#                                  border="TopBottom",
#                                  borderColour = "#000000")
#       
#       addWorksheet(wb, "Time Series", gridLines = FALSE)
#       writeData(wb, sheet = 1, sheet1, rowNames = TRUE)
#       setColWidths(wb, 1, cols = 2:(ncol(sheet1)+1), widths = 20)
#       addStyle(wb, sheet = 1, headerStyle, rows = 1, cols = 1:(ncol(sheet1)+1), gridExpand = TRUE)
#       
#       addWorksheet(wb, "Constant", gridLines = FALSE)
#       writeData(wb, sheet = 2, sheet2, rowNames = TRUE)
#       setColWidths(wb, 2, cols = 2:(ncol(sheet2)+1), widths = 20)
#       addStyle(wb, sheet = 2, headerStyle, rows = 1, cols = 1:(ncol(sheet2)+1), gridExpand = TRUE)
#       
#       addWorksheet(wb, "By Month", gridLines = FALSE)
#       writeData(wb, sheet = 3, sheet3, rowNames = TRUE)
#       setColWidths(wb, 3, cols = 3:(ncol(sheet3)+1), widths = 20)
#       addStyle(wb, sheet = 3, headerStyle, rows = 1, cols = 1:(ncol(sheet3)+1), gridExpand = TRUE)
#       
#       addWorksheet(wb, "By Hour", gridLines = FALSE)
#       writeData(wb, sheet = 4, sheet4, rowNames = TRUE)
#       setColWidths(wb, 4, cols = 3:(ncol(sheet4)+1), widths = 20)
#       addStyle(wb, sheet = 4, headerStyle, rows = 1, cols = 1:(ncol(sheet4)+1), gridExpand = TRUE)
#       
#       addWorksheet(wb, "By Hour and Month", gridLines = FALSE)
#       writeData(wb, sheet = 5, sheet5, rowNames = TRUE)
#       setColWidths(wb, 5, cols = 4:(ncol(sheet5)+1), widths = 20)
#       addStyle(wb, sheet = 5, headerStyle, rows = 1, cols = 1:(ncol(sheet5)+1), gridExpand = TRUE)
#       
#       addWorksheet(wb, "By Direction", gridLines = FALSE)
#       writeData(wb, sheet = 6, sheet6, rowNames = TRUE)
#       setColWidths(wb, 6, cols = 4:(ncol(sheet6)+1), widths = 20)
#       addStyle(wb, sheet = 6, headerStyle, rows = 1, cols = 1:(ncol(sheet6)+1), gridExpand = TRUE)
#       
#       saveWorkbook(wb, file = paste0(session.token,"/Shear Analysis/03 Tables/",all_combinations_list[i_comb],"/",systems_name,"-Shear-All-Method-Data.xlsx"),
#                    overwrite = TRUE)
#       
#       colors <- c("lightblue", "lightgreen", "lightyellow", "lightpink", "lavender", "lightgrey")
#       
#       # Define alternating styles for datasets
#       data_styles <- lapply(colors, function(color) createStyle(fgFill = color))
#       if(all_combinations_list[i_comb] %>% nchar() > 31){
#         components <- unlist(strsplit(all_combinations_list[i_comb], "_"))
#         paste(components[1], components[2], "...", components[(length(components)-1)], components[length(components)], sep = "_") -> new_sheet_name
#       }else{
#         all_combinations_list[i_comb] -> new_sheet_name
#       }
#       
#       
#       addWorksheet(wb1,new_sheet_name)
#       interval <- 4
#       start_col <- 1
#       sheet2 %>%
#         select(-matches("ws_pl|ws_ll"))->sheet2
#       sheet4 %>% 
#         select(-matches("ws_pl|ws_ll"))->sheet4
#       sheet5 %>%
#         select(-matches("ws_pl|ws_ll"))->sheet5
#       sheet6 %>% 
#         select(-matches("ws_pl|ws_ll"))->sheet6
#       sheet3 %>% 
#         select(-matches("ws_pl|ws_ll"))->sheet3
#       sheet1 %>% 
#         select(-matches("ws_pl|ws_ll"))->sheet1
#       
#       datasets<-list(sheet2,sheet3,sheet4,sheet6,sheet5,sheet1)
#       for (i in seq_along(datasets)) {
#         
#         header_style <- createStyle(
#           fontSize = 12, 
#           fontColour = "black", 
#           fgFill = colors[i %% length(colors) + 1],
#           halign = "center", 
#           textDecoration = "bold", 
#           border = "Bottom"
#         )
#         
#         writeData(wb1, sheet = new_sheet_name, x = datasets[[i]], startRow = 3,startCol = start_col,headerStyle = header_style)
#         setColWidths(wb1, sheet = new_sheet_name, cols = start_col:(ncol(datasets[[i]])+1), widths = (20))
#         
#         # Get dimensions of the written data
#         num_rows <- nrow(datasets[[i]]) + 1 # Includes the header
#         num_cols <- ncol(datasets[[i]])
#         
#         # Apply data style
#         addStyle(wb1, sheet = new_sheet_name, style = data_styles[[i %% length(data_styles) + 1]],
#                  rows = 4:(num_rows + 3), cols = start_col:(start_col + num_cols - 1), gridExpand = TRUE)
#         
#         
#         # Update column start for next dataset
#         start_col <- start_col + num_cols + interval
#         #start_col <- start_col + ncol(datasets[[i]]) + interval
#       }
#       print("Created new template")
#       saveWorkbook(wb1, file = paste0(session.token,"/Shear Analysis/03 Tables/","New_template.xlsx"),
#                    overwrite = TRUE)
#       
#       print("The new template has been ended")
#       print("Line #8324")
#     })
#     
#   }
#   
#   list("constant_report_table" = constant_report,
#        "bymonth_report_table" = bymonth_report,
#        "byhour_report_table" = byhour_report,
#        "powerlawtable" = powerlawtable_report,
#        "bymonthhourtable" = bymonth_hour_report) %>% saveRDS(paste0(session.token, "/Report_Tables.rds"))
#   
#   mean_momm_sensors_excel<- function(){
#     
#     ts_master_comb %>% 
#       colnames()->ws_colnames
#     
#     
#     filtered_columns <- ws_colnames[str_detect(ws_colnames, "^ws_\\d+")]
#     
#     
#     data <- ts_master_comb  # Replace with your actual data frame
#     
#     # Initialize an empty named vector to store MOMM values
#     momm_values <- vector("double", length(filtered_columns))
#     names(momm_values) <- filtered_columns
#     
#     # Loop over the filtered column names and calculate MOMM
#     for (sensor in filtered_columns) {
#       momm_values[sensor] <- momm_calc(data, sensor)
#     }
#     
#     column_means <- sapply(ts_master_comb[filtered_columns], mean, na.rm = TRUE)
#     
#     results_tibble <- tibble(
#       sensor = names(column_means),
#       mean = column_means,
#       momm = momm_values
#     )
#     
#     return (results_tibble)
#   }
#   
#   #extrapolation plot ================
#   
#   wind_comparison_plot_report <- function(input.summary_ht){
#     print("wind_comparison_plot")
#     
#     input.summary_ht -> xxx2 
#     
#     if(xxx2 == "NA"){
#       ggplot() +
#         theme(plot.caption = element_text(hjust=1,size=10,face="bold",color="red"))+
#         theme(panel.background = element_rect(fill="white",color="black",size=1),
#               panel.grid.major = element_line(color="#f1f1f1",size=0.3),
#               panel.grid.minor = element_line(color="#f1f1f1",size=0.05))+
#         annotate("text", x ='', y ='', label = "No Target Height Selected",size=13)+
#         theme(axis.text = element_blank(),
#               axis.ticks = element_blank(),
#               axis.title = element_blank(),)-> plot_empty1
#       plot_empty1
#     }else{
#       
#       all_comb_extrapolation_comb  %>%
#         filter(`Height [M]` == input.summary_ht) %>% 
#         rename("Height[m]" = `Height [M]`,
#                "MoMM" = `MoMM [m/s]`) -> allheights_means
#       
#       allheights_means %>% 
#         create_wind_comparision_graph(xxx2,client_mast_name_rec,paste0("Wind Comparison Plot at ",xxx2,"m"))
#       
#     }
#     
#   }
#   
#   
#   tryCatch({
#     system_name <- client_mast_name_rec
#     for (height in req(new_heights)){
#       new_heights -> target_heights
#       # for(j in 1:length(target_heights)){
#       wind_comparison_location <- paste0(session.token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
#       wind_comparison_plot_report(height)+
#         theme(panel.background = element_rect(fill = "white",
#                                               color = "white",
#                                               size = 1),
#               plot.background = element_rect(fill = "white",
#                                              color = "white",
#                                              size = 1),
#               panel.grid.major = element_line(color = "#F1F1F1", size = 0.3),
#               panel.grid.minor = element_line(color = "#F1F1F1", size = 0.05),
#               plot.title = element_text(face = "bold", size = 33),
#               plot.subtitle = element_text(face = "bold", size = 20),
#               axis.title = element_text(face = "bold", size = 25),
#               axis.text = element_text(face = "bold", size = 20),
#               legend.text = element_text(face = "bold", size = 20),
#               legend.title = element_text(face = "bold", size = 25),
#               legend.position = "bottom" ,  legend.key.size = unit(1, "cm"),
#               legend.key.width = unit(1, "cm"),
#               legend.key.height = unit(0.8, "cm"),
#               axis.ticks = element_blank()) ->wc_plot
#       
#       ggsave(wind_comparison_location,plot = wc_plot,
#              width = 20,height = 10,units = "in",dpi = 100)
#       add_logo(wind_comparison_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
#         image_write(wind_comparison_location)
#       
#       
#     }
#   },error = function(e){
#     cat("ERROR :",conditionMessage(e), "\n")
#     wind_comparison_location <- paste0(session.token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
#     ggsave(wind_comparison_location, plot = no_data_plot(),
#            width = 20,height = 10,units = "in",dpi = 100)
#     
#   })
#   ## Define the worksheet for writing the data
#   addWorksheet(wb1,'System Summary')
#   print("It has started System Summary")
#   
#   title_style <- createStyle(
#     fontSize = 16,
#     fontColour = "white",
#     fgFill = "darkblue",
#     halign = "center",
#     valign = "center",
#     textDecoration = "bold"
#   )
#   
#   # Merge first three rows and add title
#   mergeCells(wb1, sheet = "System Summary", rows = 1:3, cols = 1:40)
#   writeData(wb1, sheet = "System Summary", x = "Shear Summary", startRow = 1, startCol = 1)
#   addStyle(wb1, sheet = "System Summary", style = title_style, rows = 1:3, cols = 1:40, gridExpand = TRUE)
#   
#   paste(input.alpha, collapse = " ")->input_alpha
#   paste(input.z0,collapse = " ")->input_z0
#   system_summary_data_excel %>%
#     add_row(`Project Details` = c("Alpha Value","Z0 value"),
#             `Client Details` = c(input_alpha,input_z0)
#     ) ->system_summary_data_excel
#   
#   # Check and fix encoding issues
#   system_summary_data_excel <- system_summary_data_excel %>%
#     mutate_all(~ stringi::stri_trans_general(., "latin-ascii")) %>% # Convert to ASCII
#     mutate_all(~ gsub("\\[\\\\xb0\\]", "°", .)) # Replace problematic characters
#   
#   # Re-encode all columns to UTF-8
#   system_summary_data_excel <- system_summary_data_excel %>%
#     mutate_all(~ stringi::stri_enc_toutf8(.))
#   
#   
#   # Define the style for the merged cell
#   merged_style <- createStyle(
#     fontSize = 14, 
#     fontColour = "white", 
#     fgFill = "darkblue", 
#     halign = "center", 
#     valign = "center", 
#     textDecoration = "bold"
#   )
#   
#   
#   header_style <- createStyle(fontSize = 12, fontColour = "#FFFFFF",
#                               fgFill = "#4F81BD", halign = "CENTER",
#                               textDecoration = "Bold", border = "TopBottom")
#   
#   cell_style <- createStyle(fgFill = "#D9E1F2", halign = "CENTER")
#   mean_momm_sensors_excel()->df_primary_momm
#   writeData(wb1,sheet = "System Summary",system_summary_data_excel,1, startRow = 5)
#   setColWidths(wb1, sheet ="System Summary", cols = 1:(ncol(system_summary_data_excel)+1), widths = (20))
#   addStyle(wb1, sheet = "System Summary", style = header_style,
#            rows = 5, cols = 1:(1+ ncol(system_summary_data_excel) - 1), gridExpand = TRUE)
#   
#   addStyle(wb1, sheet = "System Summary", style = cell_style,
#            rows = 6:(nrow(system_summary_data_excel)+5), cols = 1:(1+ ncol(system_summary_data_excel) - 1), gridExpand = TRUE)
#   
#   writeData(wb1,sheet = "System Summary",df_primary_momm,5, startRow = 5)
#   setColWidths(wb1, sheet ="System Summary", cols = 5:(ncol(df_primary_momm)+1), widths = (20))
#   addStyle(wb1, sheet = "System Summary", style = header_style,
#            rows = 5, cols = 5:(5 + ncol(df_primary_momm) - 1), gridExpand = TRUE)
#   
#   addStyle(wb1, sheet = "System Summary", style = cell_style,
#            rows = 6:(nrow(df_primary_momm) + 5), cols = 5:(5+ ncol(df_primary_momm) - 1), gridExpand = TRUE)
#   start_col2<-10
#   interval_2 <- 4
#   for (i in all_combinations_list){
#     all_comb_extrapolation_comb %>% 
#       filter(Combination %in% i)->df1
#     writeData(wb1,sheet = "System Summary",df1,start_col2, startRow = 5)
#     setColWidths(wb1, sheet ="System Summary", cols = start_col:(ncol(df1)+1), widths = (20))
#     
#     # Apply styles
#     addStyle(wb1, sheet = "System Summary", style = header_style,
#              rows = 5, cols = start_col2:(start_col2 + ncol(df1) - 1), gridExpand = TRUE)
#     
#     addStyle(wb1, sheet = "System Summary", style = cell_style,
#              rows = 6:(nrow(df1) + 4), cols = start_col2:(start_col2 + ncol(df1) - 1), gridExpand = TRUE)
#     
#     start_col2 <- start_col2 + ncol(df1) + interval_2
#     
#   }
#   saveWorkbook(wb1, file = paste0(session.token,"/Shear Analysis/03 Tables/","New_template.xlsx"),
#                overwrite = TRUE)
#   
#   print('It has ended the System summary')
#   return(all_comb_extrapolation_comb)
# }



get_extrapolation_data <- function(input.select_height, input.drop_na_check, all_combinations_list,
                                   input.alpha, input.z0, session.token, client_mast_name_rec,
                                   input.bin_frequency_bymonth, input.bin_frequency_timestamp,
                                   input.bin_frequency_byhour, input.bin3, configutation_selected,
                                   input.summary_ht,system_summary_data_excel, 
                                   combination_selected_new, law_selected_new, extrapolation_table_new){
  
  source("wind_functions.R", local = T)
  
  all_comb_extrapolation_temp <- tibble()
  constant_report <- tibble()
  bymonth_report <- tibble()
  byhour_report <- tibble()
  powerlawtable_report <- tibble()
  bymonth_hour_report <- tibble()
  systems_name <- client_mast_name_rec
  wb1 <- createWorkbook()
  
  system_counts <- 1
  
  for (i_comb in 1:length(all_combinations_list)) {
    print(paste0("====================================================i_comb ==== ", all_combinations_list[i_comb]))
    # print("########## read parquet files ############################################## ") 
    {
      combination_ex <- all_combinations_list[i_comb]
      
      folder_path <- paste0(session.token, '/', combination_ex)
      if (!dir.exists(folder_path)) {
        
        if (input.drop_na_check) {
          folder_path <- paste0(session.token,'/without_na/', combination_ex)
        } else {
          folder_path <- paste0(session.token, '/with_na/', combination_ex)
        }
      }
      data_from_cron_all_comb <- read_parquet_files_in_folder(folder_path)
    }
    
    # common reactives across methods =================
    new_heights_fun <- function(){
      req(input.select_height) %>% as.numeric()
    }
    new_heights <- new_heights_fun()
    
    hts_for_computation_reactive_comb_fun <- function(){
      
      combination_ex %>% 
        # hts_for_computation_reactive() %>% 
        str_split(pattern = "_") %>% 
        unlist()
      
    }
    hts_for_computation_reactive_comb <- hts_for_computation_reactive_comb_fun()
    
    windsensor_input_comb_fun <- function(){
      ##print("windsensor_input")
      
      data_from_cron_all_comb$winddata_mean0 %>%
        colnames() %>%
        get_ws_for_all_ht() -> filesensors 
      # choices[1] -> comb_sel
      comb_sel <- combination_ex
      
      comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
      
      filesensors %>% 
        enframe() %>% 
        mutate(dig = value %>% parse_number() %>% round(4)) %>% 
        filter(dig %in% hts) %>% 
        mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
        filter(l3 == F) %>% 
        pull(value)
    }
    windsensor_input_comb <- windsensor_input_comb_fun()
    
    optimal_heights_rec_comb_fun <- function(){
      
      ##print("optimal_heights_rec_comb")
      tibble(input_heights = new_heights,
             nearest_sensor_heights = new_heights %>%
               map_dbl(get_nearest_height_val,
                       req(windsensor_input_comb) %>%
                         parse_number()),
             nearest_override_sensor_heights = new_heights %>%
               map_dbl(get_nearest_height_val,
                       req(hts_for_computation_reactive_comb) %>% as.numeric())) -> df 
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        dplyr::select(starts_with("ws")) %>% 
        colnames() %>% 
        get_ws_for_all_ht() %>% 
        enframe() %>% 
        rename(nearest_override_sensor_heights_colname = value) %>%
        mutate(nearest_sensor_heights = nearest_override_sensor_heights_colname %>% parse_number()) %>%
        group_by(nearest_sensor_heights) %>% 
        mutate(count = n()) %>% 
        mutate(l1 = (count == 1)) %>% 
        mutate(l2 =  nearest_override_sensor_heights_colname %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_syn_|_ne_|_sd_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")) %>% 
        filter(l1 == T | l2 == F) %>% 
        ungroup() %>% 
        mutate(l3 = nearest_override_sensor_heights_colname %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
        filter(l3 == F) %>% 
        filter(nearest_sensor_heights %in% df$nearest_sensor_heights) %>% 
        dplyr::select("nearest_sensor_heights","nearest_override_sensor_heights_colname") -> new_col_df
      
      left_join(df,new_col_df,by = "nearest_sensor_heights") ->ohr
    }
    optimal_heights_rec_comb <- optimal_heights_rec_comb_fun()
    
    max_height_sensor_name_optimal_table_rec_fun <- function(){
      print("max_height_sensor_name_optimal_table_rec")
      optimal_heights_rec_comb %>% 
        pull(nearest_override_sensor_heights) %>%
        max() -> max_height_optimal_table
      
      optimal_heights_rec_comb  %>%  
        filter(nearest_override_sensor_heights == max_height_optimal_table) %>% 
        slice(1) %>% 
        pull(nearest_override_sensor_heights_colname) 
    }
    max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_fun()
    
    ###### Constant tab #################################################
    
    
    # constant reactives =======================
    constant_alpha_z0_comb_fun <- function(){
      #print("constant_alpha_z0")
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      
      data_from_cron_all_comb$constant_alpha_from_cron %>% 
        mutate(
          constant_alpha_pl_capped = case_when(
            constant_alpha_pl < input.alpha[1] ~ input.alpha[1],
            constant_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ constant_alpha_pl
          ),
          constant_z0_ll_capped = case_when(
            constant_z0_ll < input.z0[1] ~ input.z0[1],
            constant_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ constant_z0_ll
          ),
          time_window_id = row_number()
        )
    }
    constant_alpha_z0_comb <- constant_alpha_z0_comb_fun()
    
    constant_winddata_mean_az_comb_fun <- function(){
      #print("constant_winddata_mean_az")
      data_from_cron_all_comb$winddata_mean_constant %>% 
        left_join(constant_alpha_z0_comb_fun(), 
                  by = "time_window_id")
    }
    constant_winddata_mean_az_comb <- constant_winddata_mean_az_comb_fun()
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb <- winddata_mean_download_tsv_2_comb_fun()
    
    constant_winddata_mean_az_comb_fun <- function(){
      #print("constant_winddata_mean_az")
      data_from_cron_all_comb$winddata_mean_constant %>% 
        left_join(constant_alpha_z0_comb_fun(), 
                  by = "time_window_id")
    }
    constant_winddata_mean_az_comb <- constant_winddata_mean_az_comb_fun()
    
    constant_predicted_power_law_comb_fun <- function(){
      #print('constant_predicted_power_law')
      new_heights %>% 
        map_dfc(predict_constant_ws, 
                data_from_cron_all_comb$winddata_mean0,
                constant_winddata_mean_az_comb_fun()$constant_alpha_pl, 
                optimal_heights_rec_comb) -> ts_constant_alpha 
      
      
      ts_constant_alpha %>% 
        summarise_all(mean, na.rm = T) %>% 
        mutate(time_window_id = row_number()) -> alpha
      
    }
    constant_predicted_power_law_comb<-constant_predicted_power_law_comb_fun()
    
    constant_predicted_log_law_comb_fun <- function(){
      #print("constant_predicted_log_law")
      
      new_heights %>% 
        map_dfc(predict_constant_ws_log_law, 
                data_from_cron_all_comb$winddata_mean0,
                constant_winddata_mean_az_comb_fun()$constant_z0_ll, 
                optimal_heights_rec_comb) -> ts_constant_z0
      
      
      ts_constant_z0 %>% 
        summarise_all(mean, na.rm = T) %>% 
        mutate(time_window_id = row_number())
    }
    constant_predicted_log_law_comb<-constant_predicted_log_law_comb_fun()
    
    constant_master_comb_fun <- function(){
      #print("constant_master")
      constant_winddata_mean_az_comb_fun() %>% 
        left_join(left_join(constant_predicted_power_law_comb_fun(),
                            constant_predicted_log_law_comb_fun()))
    }
    constant_master_comb<-constant_master_comb_fun()
    
    value_box_ws_comb_fun <- function(){
      #print("value_box_ws")
      constant_master_comb_fun() %>% 
        create_value_box_ws(new_heights)
    }
    value_box_ws_comb<-value_box_ws_comb_fun()
    
    const_momm_comb_fun <- function(){
      
      #print("const_momm reactive")
      
      # list(new_heights,
      #      optimal_heights_rec(),
      #      input$summary_ht,
      #      constant_winddata_mean_az(),
      #      winddata_mean_download_tsv_2_comb()) -> const_list_super
      
      constant_winddata_mean_az_comb_fun() %>%
        select(c(ts,constant_alpha_pl,time_window_id)) -> constantz
      
      winddata_mean_download_tsv_2_comb_fun() %>%
        select(-contains("WD")) %>%
        mutate(time_window_id= row_number())  -> timeseries_constant
      
      timeseries_constant %>%
        mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
        mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
      
      new_heights %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_constant_all,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "constant_alpha_pl") %>%
        mutate(time_window_id = row_number()) -> predicted_windspeed_constant
      
      timeseries_constant_all %>%
        left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
      
      # data_for_momm_constant %>%
      #   select(contains(paste0("ws_pl_",new_heights,"_m_s"))) %>%
      #   pull() %>%
      #   mean(na.rm = T) -> simple_mean_constant
      
      # data_for_momm_ts 
      
      
      vector_momm_pl<-c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_constant_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "constant_alpha_pl") %>%
          mutate(time_window_id = row_number()) -> predicted_windspeed_constant
        
        timeseries_constant_all %>%
          left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
        
        get_tab_alldata_power_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
        get_method_momm(tab_alldata) -> constant_momm 
        vector_momm_pl <- c(vector_momm_pl, constant_momm)
      }
      constant_momm_tibble_pl = tibble("Law" = "power",
                                       "Height [M]" = new_heights,
                                       "MoMM [m/s]" = vector_momm_pl)
      
      
      constant_winddata_mean_az_comb_fun() %>%
        select(c(ts,constant_z0_ll,time_window_id)) -> constantz
      
      winddata_mean_download_tsv_2_comb_fun() %>%
        select(-contains("WD")) %>%
        mutate(time_window_id= row_number())  -> timeseries_constant
      
      timeseries_constant %>%
        mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
        mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
      
      
      # data_for_momm_constant %>%
      #   select(contains(paste0("ws_ll_",req(new_heights) ,"_m_s"))) %>%
      #   pull() %>%
      #   mean(na.rm = T) -> simple_mean_constant
      
      #get_tab_alldata_log_law(data_for_momm_constant, new_heights) -> tab_alldata_constant
      # constant_momm_vector_ll = c()
      vector_momm_ll <- c()
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_constant_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "constant_z0_ll") %>%
          mutate(time_window_id = row_number()) -> predicted_windspeed_constant
        timeseries_constant_all %>%
          left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
        get_tab_alldata_log_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
        get_method_momm(tab_alldata) -> constant_momm 
        vector_momm_ll <- c(vector_momm_ll, constant_momm)
      }
      
      constant_momm_tibble_ll = tibble("Law" = "log",
                                       "Height [M]" = new_heights,
                                       "MoMM [m/s]" = vector_momm_ll)
      
      rbind(constant_momm_tibble_pl, constant_momm_tibble_ll) ->const_tibble
      
      value_box_ws_comb_fun() -> df1 
      
      
      df1 %>% 
        rename(`Height [M]` = `Height [m]`)-> df1
      df1 %>% 
        left_join(const_tibble, by = c("Law","Height [M]"))->df1
      
      
    }
    const_momm_comb<-const_momm_comb_fun()
    
    
    # all reactives required for downlading plots and tables ->> numbers and stuff 
    # simulta saving plot in session 
    
    #variable used 
    client_mast_name_rec
    
    # constant plot download reactives ===========
    winddata_mean_fun <- function(){
      
      print("winddata_mean start")
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(req(windsensor_input_comb))){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(req(windsensor_input_comb)),contains("wd"))) -> df
        
        
        if(input.drop_na_check == T){
          df %>% 
            drop_na(-c(contains("wd"))) -> df
        } 
        
        
        df %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      print("winddata_mean end")
      wsmean
      
    }
    winddata_mean <- winddata_mean_fun()
    
    constant_predicted_power_law_constant_plot_fun <- function(){
      print('constant_predicted_power_law_constant_plot')
      
      constant_winddata_mean_az_comb %>%
        select(c(ts,constant_alpha_pl,time_window_id)) -> constantz 
      
      winddata_mean %>%
        select(-contains("WD")) %>%
        mutate(time_window_id= row_number())  -> timeseries_constant 
      
      timeseries_constant %>%
        mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
        mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all 
      
      new_heights %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_constant_all,
                new_heights %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec_comb) %>%
                  parse_number(),
                "constant_alpha_pl") %>%
        mutate(time_window_id = row_number()) -> predicted_windspeed_constant1 
      
      timeseries_constant_all %>%
        left_join(predicted_windspeed_constant1, 
                  by="time_window_id")%>%
        select(c(date_time,
                 contains(paste0("ws_pl_",new_heights,"_m_s")))) -> data_for_momm_constant 
      
      data_for_momm_constant %>% 
        dplyr::select(-1) %>%
        colnames() -> wscolsnames
      
      wscolsnames %>%
        map_dfc(momm_calculation, data_for_momm_constant) %>%
        mutate(ts = 1) %>%
        mutate(time_window_id = 1) -> constant_momm 
      
    }
    constant_predicted_power_law_constant_plot <- constant_predicted_power_law_constant_plot_fun()
    
    constant_predicted_log_law_constant_plot_fun <- function(){
      
      constant_winddata_mean_az_comb %>%
        select(c(ts,constant_z0_ll,time_window_id)) -> constantz 
      
      winddata_mean %>%
        select(-contains("WD")) %>%
        mutate(time_window_id= row_number())  -> timeseries_constant 
      
      timeseries_constant %>%
        mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
        mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all 
      
      new_heights %>%
        as.numeric() %>%
        map_dfc(add_col_to_df_log_law,
                timeseries_constant_all,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "constant_z0_ll") %>%
        mutate(time_window_id = row_number()) -> predicted_windspeed_constant 
      
      timeseries_constant_all %>%
        left_join(predicted_windspeed_constant, by="time_window_id") %>% 
        select(c(date_time,
                 contains(paste0("ws_ll_",new_heights,"_m_s"))))-> data_for_momm_constant 
      
      data_for_momm_constant %>% 
        dplyr::select(-1) %>%
        colnames() -> wscolsnames 
      
      wscolsnames %>%
        map_dfc(momm_calculation, data_for_momm_constant) %>%
        mutate(time_window_id = 1) -> constant_momm_ll 
      
      
    }
    constant_predicted_log_law_constant_plot <- constant_predicted_log_law_constant_plot_fun()
    
    constant_predicted_power_law_transposed_fun <- function(){
      print("constant_predicted_power_law_transposed")
      constant_predicted_power_law_constant_plot %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    constant_predicted_power_law_transposed <- constant_predicted_power_law_transposed_fun()
    
    constant_predicted_log_law_transposed_fun <- function(){
      print("constant_predicted_log_law_transposed")
      constant_predicted_log_law_constant_plot %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    constant_predicted_log_law_transposed <- constant_predicted_log_law_transposed_fun()
    
    constant_predicted_transposed_fun <- function(){
      print("constant_predicted_transposed")
      constant_predicted_power_law_transposed %>% 
        left_join(constant_predicted_log_law_transposed, 
                  by = "height") %>% 
        select(height,predicted_wind_speeds_pl,
               predicted_wind_speeds_ll) %>% 
        pivot_longer(-height,names_to = "law",
                     values_to = "ws") %>% 
        mutate(law = law %>% 
                 factor() %>% 
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll"))
    }
    constant_predicted_transposed <- constant_predicted_transposed_fun()
    
    heights_rec_fun <- function(){
      print("heights_rec")
      seq(0,260,by = 1)
    }
    heights_rec <- heights_rec_fun()
    
    constant_predicted_power_law_ml_fun <- function(){
      
      print("constant_predicted_power_law_ml")
      
      heights_rec  %>%
        map_dfc(add_col_to_df, 
                constant_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "constant_alpha_pl_capped") %>% 
        mutate(time_window_id = row_number()) -> my_data2 
      return(my_data2)
    }
    constant_predicted_power_law_ml <- constant_predicted_power_law_ml_fun()
    
    constant_predicted_log_law_ml_fun <- function(){
      print("constant_predicted_log_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df_log_law, 
                constant_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "constant_z0_ll_capped") %>% 
        mutate(time_window_id = row_number())
    }
    constant_predicted_log_law_ml <- constant_predicted_log_law_ml_fun()
    
    constant_predicted_power_law_transposed_ml_fun <- function(){
      print("constant_predicted_power_law_transposed_ml")
      constant_predicted_power_law_ml %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    constant_predicted_power_law_transposed_ml <- constant_predicted_power_law_transposed_ml_fun()
    
    constant_predicted_log_law_transposed_ml_fun <- function(){
      print("constant_predicted_log_law_transposed_ml")
      constant_predicted_log_law_ml %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% parse_number())
    }
    constant_predicted_log_law_transposed_ml <- constant_predicted_log_law_transposed_ml_fun()
    
    constant_predicted_transposed_ml_fun <- function(){
      print("constant_predicted_transposed_ml")
      constant_predicted_power_law_transposed_ml %>% 
        left_join(constant_predicted_log_law_transposed_ml, 
                  by = "height") %>% 
        select(height,predicted_wind_speeds_pl,
               predicted_wind_speeds_ll) %>% 
        pivot_longer(-height,names_to = "law",
                     values_to = "ws") %>% 
        mutate(law = law %>% factor() %>% 
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll"))
    }
    constant_predicted_transposed_ml <- constant_predicted_transposed_ml_fun()
    
    value_box_alpha_z0_fun <- function(){
      print("value_box_alpha_z0")
      constant_master_comb %>% 
        create_value_box_alpha_z0()
      
    }
    value_box_alpha_z0 <- value_box_alpha_z0_fun()
    
    ws_constant_fun <- function(){
      print("ws_constant")
      
      data_from_cron_all_comb$winddata_mean_constant %>% 
        pivot_longer(-c(ts,time_window_id), 
                     names_to = "sensor", 
                     values_to = "ws") %>% 
        separate(sensor, 
                 into = c("c1","ht","stat","m","s"), 
                 sep = "_", 
                 convert = TRUE) %>%
        dplyr::select(-c(c1,stat,m,s)) %>% 
        mutate(x = log(ht),
               yp = log(ws))
    }
    ws_constant <- ws_constant_fun()
    
    constant_plot_fun <- function(){
      
      print("constant_plot_download")
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }
      
      ws_constant %>% 
        create_constant_plot(constant_predicted_transposed,
                             constant_predicted_transposed_ml,
                             heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),new_height,client_mast_name_rec,"Constant Plot", value_box_alpha_z0)
      
    }
    constant_plot <- constant_plot_fun()
    
    
    
    
    
    
    
    add_theme_plot <- theme(panel.background = element_rect(fill = "white",
                                                            color = "white",
                                                            size = 1),
                            plot.background = element_rect(fill = "white",
                                                           color = "white",
                                                           size = 1),
                            panel.grid.major = element_line(color = "#F1F1F1", size = 0.3),
                            panel.grid.minor = element_line(color = "#F1F1F1", size = 0.05),
                            plot.title = element_text(face = "bold", size = 33),
                            plot.subtitle = element_text(face = "bold", size = 20),
                            axis.title = element_text(face = "bold", size = 25),
                            axis.text = element_text(face = "bold", size = 20),
                            legend.text = element_text(face = "bold", size = 20),
                            legend.title = element_text(face = "bold", size = 25),
                            legend.position = "right" ,  legend.key.size = unit(1, "cm"),
                            legend.key.width = unit(1, "cm"),
                            legend.key.height = unit(0.8, "cm"),
                            axis.ticks = element_blank())
    
    
    print("report_plots_table_download_constant")
    
    tryCatch({
      dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Constant/",all_combinations_list[i_comb]))
      print("report_plots_table_download_constant=============================")
      constant_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Constant/",all_combinations_list[i_comb],"/Constant-Shear-Profile-Plot.png")
      ggsave(constant_plot_location,plot = constant_plot + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(constant_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(constant_plot_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      constant_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Constant/",all_combinations_list[i_comb],"/Constant-Shear-Profile-Plot.png")
      ggsave(constant_plot_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    
    print("report_plots_table_download_constant end")
    
    # constant table report reactive ==========
    
    ################################################## Timestamp reactives ################################
    
    ts_alpha_z0_comb_fun <- function(){
      #print("ts_alpha_z0")  
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      data_from_cron_all_comb$ts_alpha_z0_cron %>% 
        mutate(
          ts_alpha_pl_capped = case_when(
            ts_alpha_pl < input.alpha[1] ~ input.alpha[1],
            ts_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ ts_alpha_pl
          ),
          ts_z0_ll_capped = case_when(
            ts_z0_ll < input.z0[1] ~ input.z0[1],
            ts_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ ts_z0_ll
          ),
          ts_u_star = 0.4 * ts_slope_ll,
          time_window_id = row_number()
        ) -> ts_alpha_z0
      # End ts_alpha_z0 ----
      #print("time stamp ended =============== ")
      ts_alpha_z0
    }
    ts_alpha_z0_comb<-ts_alpha_z0_comb_fun()
    
    winddata_mean_ts_comb_fun <- function(){
      #print("winddata_mean_ts")
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      #print("winddata_mean end")
      wsmean
      
    }
    winddata_mean_ts_comb<-winddata_mean_ts_comb_fun()
    
    ts_winddata_mean_az_comb_fun <- function(){
      #print("ts_winddata_mean_az")
      
      winddata_mean_ts_comb %>% 
        left_join(ts_alpha_z0_comb, by = "date_time") %>% 
        mutate(ts = n() %>% as.numeric())
    }
    ts_winddata_mean_az_comb<-ts_winddata_mean_az_comb_fun()
    
    ts_predicted_power_law_comb_fun <- function(){
      #print("ts_predicted_power_law")
      new_heights %>% 
        map_dfc(predict_ts_ws,ts_winddata_mean_az_comb, optimal_heights_rec_comb) %>% 
        as_tibble() 
      
    }
    ts_predicted_power_law_comb<-ts_predicted_power_law_comb_fun()
    
    ts_predicted_log_law_comb_fun <- function(){
      
      #print("ts_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                ts_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "ts_z0_ll_capped")
    }
    ts_predicted_log_law_comb<-ts_predicted_log_law_comb_fun()
    
    ts_master_comb_fun <- function(){
      #print("ts_master")
      
      ts_winddata_mean_az_comb %>% 
        cbind(ts_predicted_power_law_comb,ts_predicted_log_law_comb ) %>% 
        mutate(time_window_id = row_number()) 
    }
    ts_master_comb<-ts_master_comb_fun()
    create_summary_ts(ts_master_comb) %>% 
      mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
      mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts
    
    summary_ts$name %>% 
      map_dfc(momm_calculation, ts_master_comb) %>% 
      pivot_longer(tidyselect::everything()) %>% 
      rename(momm = value) -> mommts
    
    
    summary_ts %>% 
      left_join(mommts) %>% 
      mutate(`Height [M]` = name %>% parse_number()) %>% 
      dplyr::select(-name) %>% 
      rename(Law = rowname,
             `MoMM [m/s]` = momm,
             `Windspeed [m/s]` = mean_ws) %>% 
      dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_ts_table
    
    # timeseries plot download ==========
    ts_overlay_freq_dist_plot_fun <- function(){
      print("ts_overlay_freq_dist_plot")
      system_name <- client_mast_name_rec
      ts_master_comb %>% 
        create_ts_overlay_freq_dist_plot(input.bin_frequency_timestamp,
                                         input.alpha,
                                         max_height_sensor_name_optimal_table_rec,system_name,"Timestamp Plot")
    }
    ts_overlay_freq_dist_plot <- ts_overlay_freq_dist_plot_fun()
    
    ts_alpha_static_plot_fun <- function() {
      alpha_min <- min(input.alpha)
      alpha_max <- max(input.alpha)
      
      # Cap alpha values between -0.3 and 1.3
      capped_min_alpha <- max(alpha_min, -0.3)
      capped_max_alpha <- min(alpha_max, 1.3)
      
      subtitle_text <- paste0("Alpha capped at ", capped_min_alpha, " to ", capped_max_alpha)
      
      ts_master_comb %>%
        ggplot(aes(x = date_time, y = ts_alpha_pl)) +
        geom_line() +
        labs(
          x = " ",
          y = "Power Law Shear Alpha",
          title = client_mast_name_rec,
          subtitle = subtitle_text
        ) +
        scale_x_datetime(date_labels = "%b %Y") +
        geom_hline(yintercept = c(1.3, -1), colour = c("blue", "red"), linetype = 2)
    }
    ts_alpha_static_plot <- ts_alpha_static_plot_fun()
    
    dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb]))
    tryCatch({
      timestamp_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Histogram-Plot.png")
      ggsave(timestamp_plot_location,plot = ts_overlay_freq_dist_plot + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(timestamp_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(timestamp_plot_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      timestamp_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Histogram-Plot.png")
      ggsave(timestamp_plot_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    
    
    tryCatch({
      ts_alpha_static_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Alpha-TimeSeries-Plot.png")
      ggsave(ts_alpha_static_plot_location,plot = ts_alpha_static_plot + add_theme_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(ts_alpha_static_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(ts_alpha_static_plot_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      ts_alpha_static_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Timestamp/",all_combinations_list[i_comb],"/ByTimestamp-Alpha-TimeSeries-Plot.png")
      ggsave(ts_alpha_static_plot_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    
    ##########################By month reactives ############################################
    bymonth_alpha_z0_comb_fun <- function(){
      #print("bymonth_alpha_z0_comb")
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      data_from_cron_all_comb$by_month_from_cron %>%
        mutate(
          bymonth_alpha_pl_capped = case_when(
            bymonth_alpha_pl < input.alpha[1] ~ input.alpha[1],
            bymonth_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ bymonth_alpha_pl
          ),
          bymonth_z0_ll_capped = case_when(
            bymonth_z0_ll < input.z0[1] ~ input.z0[1],
            bymonth_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ bymonth_z0_ll
          )
        ) -> df
      
      if(!"time_window_id" %in% names(df)) {
        df <- df %>%
          mutate(time_window_id = row_number())
      }
      
      df
    }
    bymonth_alpha_z0_comb<-bymonth_alpha_z0_comb_fun()
    
    winddata_mean_bymonth_comb_fun <- function(){
      #print("winddata_mean_bymonth_comb")
      data_from_cron_all_comb$winddata_mean %>% 
        select(-contains("WD")) %>% 
        mutate(month = date_time %>% 
                 lubridate::month(label = TRUE)) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(month) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), 
                                                          mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(time_window_id = row_number())
    }
    winddata_mean_bymonth_comb<-winddata_mean_bymonth_comb_fun()
    
    bymonth_winddata_mean_az_comb_fun <- function(){
      #print("bymonth_winddata_mean_az_comb")
      winddata_mean_bymonth_comb %>% 
        left_join(bymonth_alpha_z0_comb, 
                  by = "time_window_id")
    }
    bymonth_winddata_mean_az_comb<-bymonth_winddata_mean_az_comb_fun()
    
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
    
    bymonth_predicted_power_law_comb_fun <- function(){
      #print("bymonth_predicted_power_law")
      
      new_heights %>% 
        map_dfc(add_col_to_df, 
                bymonth_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bymonth_alpha_pl") %>% 
        mutate(time_window_id = row_number())
    }
    bymonth_predicted_power_law_comb<-bymonth_predicted_power_law_comb_fun()
    
    bymonth_predicted_log_law_comb_fun <- function (){
      
      #print("bymonth_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                bymonth_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bymonth_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    bymonth_predicted_log_law_comb<-bymonth_predicted_log_law_comb_fun()
    
    
    
    bymonth_master_comb_fun  <- function(){
      #print("bymonth_master")
      bymonth_winddata_mean_az_comb %>% 
        left_join(left_join(bymonth_predicted_power_law_comb,
                            bymonth_predicted_log_law_comb)) 
      
    }
    bymonth_master_comb<-bymonth_master_comb_fun()
    
    bymonth_momm_comb_fun <-  function(){
      
      
      # list(bymonth_winddata_mean_az(),
      #      winddata_mean_download_tsv_2(),
      #      new_heights,
      #      optimal_heights_rec_comb)->mylist_super
      
      bymonth_winddata_mean_az_comb  %>%
        select(c(ts,month,bymonth_alpha_pl))->monthz
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) %>%
        mutate(time_window_id= row_number())  -> timeseries_bymonth
      
      timeseries_bymonth %>%
        left_join(monthz, by="month") ->timeseries_bymonth_all
      
      
      
      
      
      #get_tab_alldata_power_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
      vector_momm_pl = c()
      vector_mean_pl = c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_bymonth_all,
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb) %>%
                    parse_number(),
                  "bymonth_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bymonth1
        
        timeseries_bymonth_all %>%
          left_join(predicted_windspeed_bymonth1, by="time_window_id") -> data_for_momm_bymonth
        
        data_for_momm_bymonth %>%
          select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T)->simple_mean_bymonth
        vector_mean_pl <- c(vector_mean_pl, simple_mean_bymonth)
        
        get_tab_alldata_power_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
        get_method_momm(tab_alldata_bymonth) -> bymonth_momm 
        vector_momm_pl <- c(vector_momm_pl, bymonth_momm)
      }
      
      
      
      
      bymonth_momm_vector_pl = tibble("Law" = "power",
                                      "Height [M]" = new_heights,
                                      "Windspeed [m/s]" = vector_mean_pl,
                                      "MoMM [m/s]" = vector_momm_pl)
      #get_method_momm(tab_alldata_bymonth) -> bymonth_momm
      
      
      
      bymonth_winddata_mean_az_comb  %>%
        select(c(ts,month,bymonth_z0_ll))->monthz
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) %>%
        mutate(time_window_id= row_number())  -> timeseries_bymonth
      
      timeseries_bymonth %>%
        left_join(monthz, by="month") ->timeseries_bymonth_all
      
      
      
      
      #get_tab_alldata_log_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
      vector_momm_ll = c()
      vector_mean_ll = c()
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_bymonth_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "bymonth_z0_ll") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bymonth
        
        timeseries_bymonth_all %>%
          left_join(predicted_windspeed_bymonth, by="time_window_id") -> data_for_momm_bymonth
        
        data_for_momm_bymonth %>%
          select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T)->simple_mean_bymonth
        vector_mean_ll <- c(vector_mean_ll, simple_mean_bymonth)
        
        get_tab_alldata_log_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
        get_method_momm(tab_alldata_bymonth) -> bymonth_momm 
        vector_momm_ll <- c(vector_momm_ll, bymonth_momm)
      }
      
      
      
      
      bymonth_momm_vector_ll = tibble("Law" = "log",
                                      "Height [M]" = new_heights,
                                      "Windspeed [m/s]" = vector_mean_ll,
                                      "MoMM [m/s]" = vector_momm_ll)
      
      rbind(bymonth_momm_vector_pl, bymonth_momm_vector_ll) -> bymonth_momm_tibble
      
      
      
    }
    bymonth_momm_comb<-bymonth_momm_comb_fun()
    
    # by month download plot reactives =================
    
    month_threshold_rec_fun <- function(){
      print("month threshold")
      
      data_from_cron_all_comb$winddata_mean0 %>%
        colnames() -> wscols
      wscols %>%
        enframe() %>%
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd")))  -> df
        
        if(input.drop_na_check == T){
          print("yellow")
          df %>%
            drop_na(-c(contains("wd"))) -> df
        }
        
        df %>%
          get_month_threshold_table(windsensor_input_comb)%>%
          get_month_threshold(0) %>% select(month)-> with_cap
        data_from_cron_all_comb$winddata_mean0 %>%
          get_month_threshold_table(windsensor_input_comb)%>%
          get_month_threshold(0) %>% select(month)->without_cap
        inner_join(with_cap,without_cap,by=c("month"="month")) %>% pull(month) %>% as.vector()
      } else {
        NA
      }
    }
    month_threshold_rec <- month_threshold_rec_fun()
    
    bymonth_alpha_bar_graph_fun <- function(){
      print("bymonth_alpha_bar_graph")
      bymonth_master_comb -> bymonth_master
      max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table
      month_threshold_rec -> month_threshold
      create_bymonth_alpha_bar_graph(bymonth_master,
                                     max_height_sensor_name_optimal_table,
                                     month_threshold,client_mast_name_rec,"ByMonth Alpha Plot")
    }
    bymonth_alpha_bar_graph <- bymonth_alpha_bar_graph_fun()
    dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb]))
    
    tryCatch({
      month_alpha_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Bar-Graph.png")
      ggsave(month_alpha_plot_location,plot = bymonth_alpha_bar_graph + add_theme_plot,width = 20,height = 15,units = "in",dpi = 100)
      add_logo(month_alpha_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(month_alpha_plot_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      month_alpha_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Bar-Graph.png")
      ggsave(month_alpha_plot_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    
    ridge_plot_all_month_fun <- function(){
      print("ridge_plot_all_month")
      ts_master_comb -> ts_master_data 
      month_threshold_rec -> month_threshold 
      
      system_name <- client_mast_name_rec
      
      ts_master_data %>% 
        create_ridge_plot_all_month(month_threshold,input.alpha,system_name,"All Month Ridge Plot")
    }
    ridge_plot_all_month <- ridge_plot_all_month_fun()
    
    tryCatch({
      month_ridge_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Ridgeline-Plot.png")
      ggsave(month_ridge_location,plot = ridge_plot_all_month + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(month_ridge_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(month_ridge_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      month_ridge_location <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Ridgeline-Plot.png")
      ggsave(month_ridge_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    
    bymonth_predicted_power_law_transposed_fun <- function(){
      print("bymonth_predicted_power_law_transposed")
      bymonth_predicted_power_law_comb %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number()) 
    }
    bymonth_predicted_power_law_transposed <- bymonth_predicted_power_law_transposed_fun()
    
    bymonth_predicted_log_law_transposed_fun <- function(){
      print("bymonth_predicted_log_law_transposed")
      bymonth_predicted_log_law_comb %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number()) 
    }
    bymonth_predicted_log_law_transposed <- bymonth_predicted_log_law_transposed_fun()
    
    bymonth_predicted_transposed_fun <- function(){
      print("bymonth_predicted_transposed")
      
      bymonth_predicted_power_law_transposed %>% 
        left_join(bymonth_predicted_log_law_transposed, 
                  by = c("height", "time_window_id")) %>% 
        dplyr::select(height,time_window_id, 
                      predicted_wind_speeds_pl,predicted_wind_speeds_ll) %>% 
        pivot_longer(-c(height,time_window_id), 
                     names_to = "law",values_to = "ws") 
    }
    bymonth_predicted_transposed <- bymonth_predicted_transposed_fun()
    
    bymonth_predicted_power_law_ml_fun <- function(){
      print("bymonth_predicted_power_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df, 
                bymonth_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bymonth_alpha_pl_capped") %>% 
        mutate(time_window_id = row_number())
    }
    bymonth_predicted_power_law_ml <- bymonth_predicted_power_law_ml_fun()
    
    bymonth_predicted_log_law_ml_fun <- function(){
      print("bymonth_predicted_log_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df_log_law, 
                bymonth_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bymonth_z0_ll_capped") %>% 
        mutate(time_window_id = row_number())
    } 
    bymonth_predicted_log_law_ml <- bymonth_predicted_log_law_ml_fun()
    
    bymonth_predicted_power_law_transposed_ml_fun <- function(){
      print("bymonth_predicted_power_law_transposed_ml")
      bymonth_predicted_power_law_ml %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number()) 
    }
    bymonth_predicted_power_law_transposed_ml <- bymonth_predicted_power_law_transposed_ml_fun()
    
    
    bymonth_predicted_log_law_transposed_ml_fun <- function(){
      print("bymonth_predicted_log_law_transposed_ml")
      bymonth_predicted_log_law_ml %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number()) 
    }
    bymonth_predicted_log_law_transposed_ml <- bymonth_predicted_log_law_transposed_ml_fun()
    
    
    bymonth_predicted_transposed_ml_fun <- function(){
      print("bymonth_predicted_transposed_ml")
      bymonth_predicted_power_law_transposed_ml %>% 
        left_join(bymonth_predicted_log_law_transposed_ml, 
                  by = c("height", "time_window_id")) %>% 
        select(height,time_window_id, 
               predicted_wind_speeds_pl,
               predicted_wind_speeds_ll) %>% 
        pivot_longer(-c(height,time_window_id), 
                     names_to = "law",
                     values_to = "ws") 
    }
    bymonth_predicted_transposed_ml <- bymonth_predicted_transposed_ml_fun()
    
    ws_bymonth_fun <- function(){
      print("ws_bymonth")
      
      winddata_mean_bymonth_comb %>% 
        pivot_longer(-c(ts,month,time_window_id), 
                     names_to = "sensor", 
                     values_to = "ws") %>% 
        separate(sensor, 
                 into = c("c1","ht","stat","m","s"), 
                 sep = "_", 
                 convert = TRUE) %>%
        dplyr::select(-c(c1,stat,m,s)) %>% 
        filter(ws > 0) %>%
        mutate(x = log(ht),
               yp = log(ws)) 
    }
    ws_bymonth <- ws_bymonth_fun()
    
    bymonth_predicted_transposed_filtered_plot_fun <- function() {
      bymonth_predicted_transposed %>% 
        left_join(ws_bymonth %>% 
                    dplyr::select(month,time_window_id) %>% 
                    unique(),
                  by = "time_window_id") %>% 
        mutate(law = law %>% 
                 factor() %>% 
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll"))
      
    }
    bymonth_predicted_transposed_filtered_plot <- bymonth_predicted_transposed_filtered_plot_fun()
    
    
    bymonth_predicted_transposed_filtered_ml_plot_fun <- function(){
      bymonth_predicted_transposed_ml %>% 
        left_join(ws_bymonth %>% 
                    select(month,time_window_id) %>% 
                    unique(),
                  by = "time_window_id")
    }
    bymonth_predicted_transposed_filtered_ml_plot <- bymonth_predicted_transposed_filtered_ml_plot_fun()
    
    plot_all_month_funcX <- function() {
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }       
      
      month_threshold <- month_threshold_rec
      
      plotsx <- c()
      i <- 1
      for (m in month_threshold){
        plotsx[[i]] <- local({
          bymonth_predicted_transposed_filtered_plot %>%
            filter(month %in% m) -> bymonth_predicted_transposed_filtered
          bymonth_predicted_transposed_filtered_ml_plot %>%
            filter(month %in% m) -> bymonth_predicted_transposed_filtered_ml
          
          ws_bymonth %>%
            filter(month %in% m) %>%
            create_bymonth_plot(bymonth_predicted_transposed_filtered,
                                bymonth_predicted_transposed_filtered_ml,
                                heights_rec,
                                hts_for_computation_reactive_comb %>% as.numeric(),
                                new_height,client_mast_name_rec,"ByMonth Plots") 
          
        })
        
        i <- i + 1 
        
      }
      return(plotsx)
      
    }
    
    plot_all_month_funcY <- function() { 
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }    
      plotsy <- c()
      plotsy[[1]] <- local({
        
        ws_bymonth %>%
          create_bymonth_plot(bymonth_predicted_transposed_filtered_plot,
                              bymonth_predicted_transposed_filtered_ml_plot,
                              heights_rec,
                              hts_for_computation_reactive_comb %>% as.numeric(),
                              new_height,client_mast_name_rec,"ByMonth Plots")
      })
      
      
      return(plotsy)
      
    }
    grid_plot_all_month_funcX <- function() { 
      month_threshold <- month_threshold_rec
      plotsx <- c()
      i <- 1
      for (m in month_threshold){
        plotsx[[i]] <- local({
          ts_master_comb  %>% 
            create_grid_plot_selected_bymonth_max_ht(input.bin_frequency_bymonth,
                                                     input.alpha,
                                                     input.bymonth_select=m,
                                                     max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByMonth Distribution Plots") 
        })
        
        i <- i + 1 
      }
      return(plotsx)
      
    }
    
    
    grid_plot_all_month_funcY <- function() { 
      month_threshold <- month_threshold_rec
      plotsy <- c()
      plotsy[[1]] <- local({ts_master_comb  %>%
          create_grid_plot_selected_bymonth_max_ht(input.bin_frequency_bymonth,
                                                   input.alpha,
                                                   month_threshold,
                                                   max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByMonth Distribution Plots")
      })
      
      
      return(plotsy)
      
    }
    
    tryCatch({
      print("Month (All Data)")
      
      MonthplotsX <- plot_all_month_funcX()
      MonthplotsY <- plot_all_month_funcY()
      
      GridMonthplotsX <- grid_plot_all_month_funcX()
      GridMonthplotsY <- grid_plot_all_month_funcY()
      
      month_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Shear-Profile-Plots.png")
      ggsave(month_location1, plot = MonthplotsY[[1]] + add_theme_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(month_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(month_location1)
      
      month_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Distribution-plots.png")
      ggsave(month_location2, plot = GridMonthplotsY[[1]] + add_theme_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(month_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(month_location2)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      month_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Shear-Profile-Plots.png")
      ggsave(month_location1, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
      month_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Month/",all_combinations_list[i_comb],"/ByMonth-Distribution-plots.png")
      ggsave(month_location2, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    
    
    ##################################### By Direction reactives ############################
    
    bydirection_alpha_z0_comb_fun <-function(){
      #print("bydirection_alpha_z0_comb")
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      data_from_cron_all_comb$by_direction_method_from_cron %>% 
        mutate(
          bydirection_alpha_pl_capped = case_when(
            bydirection_alpha_pl < input.alpha[1] ~ input.alpha[1],
            bydirection_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ bydirection_alpha_pl
          ),
          bydirection_z0_ll_capped = case_when(
            bydirection_z0_ll < input.z0[1] ~ input.z0[1],
            bydirection_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ bydirection_z0_ll
          ),
          direction_id = row_number()
        )
    }
    bydirection_alpha_z0_comb<-bydirection_alpha_z0_comb_fun()
    
    winddata_mean_bydirection_comb_fun <- function(){
      #print("winddata_mean_bydirection_comb")
      c("N","NNE","NE","ENE","E","ESE",
        "SE","SSE","S","SSW","SW","WSW",
        "W","WNW","NW","NNW") -> direction_levels
      data_from_cron_all_comb$winddata_mean %>% 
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
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) %>% 
        group_by(direction) %>%
        mutate(direction = factor(direction, levels = direction_levels))%>% 
        arrange(direction) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), 
                                                          mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(direction_id = row_number())
    }
    winddata_mean_bydirection_comb<-winddata_mean_bydirection_comb_fun()
    
    bydirection_winddata_mean_az_comb_fun <- function(){
      #print("bydirection_winddata_mean_az_comb")
      winddata_mean_bydirection_comb %>% 
        left_join(bydirection_alpha_z0_comb, 
                  by = "direction_id")
    }
    bydirection_winddata_mean_az_comb<-bydirection_winddata_mean_az_comb_fun()
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
    
    
    bydirection_predicted_power_law_comb_fun <- function(){
      #print("bydirection_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                bydirection_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_alpha_pl") %>% 
        mutate(direction_id = row_number())
    }
    bydirection_predicted_power_law_comb <-bydirection_predicted_power_law_comb_fun()
    
    bydirection_predicted_log_law_comb_fun <- function(){
      #print("bydirection_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                bydirection_winddata_mean_az_comb_fun(),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_z0_ll") %>% 
        mutate(direction_id = row_number())
    }
    bydirection_predicted_log_law_comb<-bydirection_predicted_log_law_comb_fun()
    
    bydirection_master_fun <- function(){
      #print("bydirection_master")
      bydirection_winddata_mean_az_comb %>% 
        left_join(left_join(bydirection_predicted_power_law_comb,
                            bydirection_predicted_log_law_comb))
    }
    bydirection_master<-bydirection_master_fun()
    
    bydirection_momm_comb_fun <- function(){
      bydirection_winddata_mean_az_comb %>%
        select(c(ts,direction,bydirection_alpha_pl)) -> directionz
      winddata_mean_download_tsv_2_comb %>%
        dplyr::select(-time_window_id) %>%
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
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection
      
      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all
      vector_mean_pl <- c()
      vector_momm_pl <- c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_bydirection_all,
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb) %>%
                    parse_number(),
                  "bydirection_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bydirection1
        timeseries_bydirection_all %>%
          left_join(predicted_windspeed_bydirection1, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_bydirection
        data_for_momm_bydirection %>%
          select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_bydirection
        vector_mean_pl <- c(vector_mean_pl, simple_mean_bydirection)
        
        get_tab_alldata_power_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
        get_method_momm(tab_alldata_bydirection) -> bydirection_momm_pl
        vector_momm_pl <- c(vector_momm_pl, bydirection_momm_pl)
      }
      
      
      
      bydirection_momm_vector_pl = tibble("Law" = "power",
                                          "Height [M]" = new_heights,
                                          "Windspeed [m/s]" = vector_mean_pl,
                                          "MoMM [m/s]" = vector_momm_pl)
      
      bydirection_winddata_mean_az_comb %>%
        select(c(ts,direction,bydirection_z0_ll)) -> directionz
      
      winddata_mean_download_tsv_2_comb %>%
        dplyr::select(-time_window_id) %>%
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
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection
      
      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all
      
      
      
      vector_mean_ll <- c()
      vector_momm_ll <- c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_bydirection_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "bydirection_z0_ll") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bydirection
        
        #print("Direction done...")
        timeseries_bydirection_all %>%
          left_join(predicted_windspeed_bydirection, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_bydirection
        
        data_for_momm_bydirection %>%
          select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_bydirection
        
        vector_mean_ll <- c(vector_mean_ll, simple_mean_bydirection)
        
        get_tab_alldata_log_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
        get_method_momm(tab_alldata_bydirection) -> bydirection_momm_ll
        
        vector_momm_ll <- c(vector_momm_ll, bydirection_momm_ll)
      }
      
      bydirection_momm_vector_ll = tibble("Law" = "log",
                                          "Height [M]" = new_heights,
                                          "Windspeed [m/s]" = vector_mean_ll,
                                          "MoMM [m/s]" = vector_momm_ll)
      
      rbind(bydirection_momm_vector_pl, bydirection_momm_vector_ll) -> bydirection_tibble
      
    }
    bydirection_momm_comb<-bydirection_momm_comb_fun()
    
    # By Direction Download plot Reactives ===========================
    
    
    wdcheck_fun <- function(){
      print("wdcheck")
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      
      wscols %>% 
        enframe() %>% 
        mutate(wdcatch = value %>% str_detect("wd")) %>% 
        filter(wdcatch == T) 
    }
    wdcheck<-wdcheck_fun()
    
    ws_bydirection_fun <- function(){
      print("ws_bydirection")
      winddata_mean_bydirection_comb %>% 
        pivot_longer(-c(ts,direction,direction_id), 
                     names_to = "sensor", 
                     values_to = "ws") %>% 
        separate(sensor, 
                 into = c("c1","ht","stat","m","s"), 
                 sep = "_", 
                 convert = TRUE) %>%
        dplyr::select(-c(c1,stat,m,s)) %>% 
        filter(ws > 0) %>%
        mutate(x = log(ht),
               yp = log(ws))
    }
    ws_bydirection <-ws_bydirection_fun()
    
    direction_threshold_rec_fun <- function(){
      print("direction threshold")
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      
      if(nrow(wdcheck) != 0){
        
        wscols %>% 
          enframe() %>% 
          filter(value %in% windsensor_input_comb) -> check_data
        
        if(nrow(check_data) == length(windsensor_input_comb)){
          data_from_cron_all_comb$winddata_mean0 %>%
            dplyr::select(c(date_time,
                            all_of(windsensor_input_comb),contains("wd"))) -> df
          
          if(input.drop_na_check == T){
            
            df %>% 
              drop_na(-c(contains("wd"))) -> df
          } 
          
          df %>%
            get_direction_threshold_table(windsensor_input_comb)%>% 
            get_direction_threshold(0) %>% select(direction)-> with_cap
          data_from_cron_all_comb$winddata_mean0 %>%
            get_direction_threshold_table(windsensor_input_comb)%>% 
            get_direction_threshold(0) %>% select(direction)->without_cap
          inner_join(with_cap,without_cap,by=c("direction"="direction")) %>% pull(direction) %>% as.vector()-> direction_dropdown
          if("NA" %in% direction_dropdown){
            direction_dropdown[!(direction_dropdown %in% "NA")] 
          }else{
            direction_dropdown 
          }
        } else {
          NA
        } 
      } else {
        NA
      }
      
    }
    direction_threshold_rec<-direction_threshold_rec_fun()
    
    
    Bydirection_wind_rose_reac_fun <- function(){
      if(nrow(wdcheck) != 0) {
        bydirection_master -> bydirection.master
        direction_threshold_rec -> direction.threshold
        system_name <- client_mast_name_rec
        bydirection.master %>%
          create_windrose_graph(direction.threshold,system_name,"Wind Shear Rose") -> wind_rose_bydirection_max_ht
        
        # click_event$windrose <- wind_rose_bydirection_max_ht
        
        wind_rose_bydirection_max_ht
      } else {
        ggplot() +
          labs(title = "NO VALID WD SENSOR")
      }
    }
    Bydirection_wind_rose_reac<-Bydirection_wind_rose_reac_fun()
    
    dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb]))
    print("report_plots_table_download_direction ================ 1111111")
    tryCatch({
      direction_windrose_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Shear-WindRose.png")
      ggsave(direction_windrose_location,plot = Bydirection_wind_rose_reac + add_theme_plot,width = 15,height = 15,units = "in",dpi = 100)
      add_logo(direction_windrose_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(direction_windrose_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      direction_windrose_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Shear-WindRose.png")
      ggsave(direction_windrose_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    print("report_plots_table_download_direction ================ 22222222")
    
    
    plotdirection_diurnal_fun <-  function(){
      print("plotdirection_diurnal")
      tryCatch({
        if(nrow(req(wdcheck)) != 0){
          if(length(req(windsensor_input_comb))> 1){
            req(bydirection_master) %>% 
              filter(direction !="NA") %>% 
              create_bydirection_diurnal_master(req(max_height_sensor_name_optimal_table_rec)) -> bydirection_diurnal_master  
            bydirection_diurnal_master %>% 
              create_bydirection_diurnal_plot(client_mast_name_rec,"ByDirection Diurnal Plot") -> bydirection_diurnal_plot
            
            
            return(bydirection_diurnal_plot)
            
          }
        } else {
          return(
            ggplot() +
              labs(title = "NO VALID WD SENSOR")
          )
        }
      },error=function(e) {
        print("plotdirection_diurnal Failed")
        cat("ERROR :",conditionMessage(e), "\n")
        
        
      })
      
      
    }
    
    plotdirection_diurnal<-plotdirection_diurnal_fun()
    
    
    tryCatch({
      direction_diurnal_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Plot.png")
      ggsave(direction_diurnal_location,plot = plotdirection_diurnal + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(direction_diurnal_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(direction_diurnal_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      direction_diurnal_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Plot.png")
      ggsave(direction_diurnal_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    
    
    print("report_plots_table_download_direction ================ 333333333")
    
    
    plot_direction_propotional_fun <- function(){
      
      print("plot_direction_propotional")
      
      if(nrow(req(wdcheck)) != 0) {
        if(length(req(windsensor_input_comb))> 1){
          req(ts_master_comb) %>% 
            create_proportion_graph_bydirection(req(max_height_sensor_name_optimal_table_rec),client_mast_name_rec,"ByDirection Propotional Plot") -> proportion_graph_bydirection
          
          return(proportion_graph_bydirection)
          
          
        }
      } else {
        return(ggplot() +
                 labs(title = "NO VALID WD SENSOR")
        )
      }
      
    }
    
    plot_direction_propotional<-plot_direction_propotional_fun()
    
    
    tryCatch({
      direction_proportional_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Proportional-Plot.png")
      ggsave(direction_proportional_location,plot = plot_direction_propotional + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(direction_proportional_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(direction_proportional_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      direction_proportional_location <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Diurnal-Proportional-Plot.png")
      ggsave(direction_proportional_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    
    
    print("report_plots_table_download_direction ================ 444444444")
    
    bydirection_predicted_power_law_fun <- function(){
      print("bydirection_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                bydirection_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_alpha_pl") %>% 
        mutate(direction_id = row_number())
    }
    bydirection_predicted_power_law<-bydirection_predicted_power_law_fun()
    
    bydirection_predicted_power_law_transposed_fun <- function(){
      print("bydirection_predicted_power_law_transposed")
      bydirection_predicted_power_law %>% 
        pivot_longer(-direction_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    bydirection_predicted_power_law_transposed<-bydirection_predicted_power_law_transposed_fun()
    
    
    bydirection_predicted_log_law_fun <- function(){
      print("bydirection_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                bydirection_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_z0_ll") %>% 
        mutate(direction_id = row_number())
    }
    bydirection_predicted_log_law<-bydirection_predicted_log_law_fun()
    
    bydirection_predicted_log_law_transposed_fun <- function(){
      print("bydirection_predicted_log_law_transposed")
      bydirection_predicted_log_law %>% 
        pivot_longer(-direction_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
      
    }
    bydirection_predicted_log_law_transposed<-bydirection_predicted_log_law_transposed_fun()
    
    bydirection_predicted_transposed_fun <- function(){
      print("bydirection_predicted_transposed")
      bydirection_predicted_power_law_transposed %>% 
        left_join(bydirection_predicted_log_law_transposed, 
                  by = c("height", "direction_id")) %>% 
        select(height,direction_id, 
               predicted_wind_speeds_pl,predicted_wind_speeds_ll) %>% 
        pivot_longer(-c(height,direction_id), 
                     names_to = "law",values_to = "ws")
    }
    bydirection_predicted_transposed<-bydirection_predicted_transposed_fun()
    
    bydirection_predicted_transposed_filtered_plot_fun <- function() {
      bydirection_predicted_transposed %>% 
        left_join(ws_bydirection %>% 
                    dplyr::select(direction,direction_id) %>% 
                    unique(),
                  by = "direction_id") %>% 
        mutate(law = law %>% 
                 factor() %>% 
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll"))
      
    }
    bydirection_predicted_transposed_filtered_plot<-bydirection_predicted_transposed_filtered_plot_fun()
    
    
    bydirection_predicted_power_law_ml_fun <- function(){
      print("bydirection_predicted_power_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df, 
                bydirection_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_alpha_pl_capped") %>% 
        mutate(direction_id = row_number()) 
    }
    bydirection_predicted_power_law_ml<-bydirection_predicted_power_law_ml_fun()
    
    bydirection_predicted_power_law_transposed_ml_fun <- function(){
      print("bydirection_predicted_power_law_transposed_ml")
      bydirection_predicted_power_law_ml %>% 
        pivot_longer(-direction_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    bydirection_predicted_power_law_transposed_ml<-bydirection_predicted_power_law_transposed_ml_fun()
    
    
    bydirection_predicted_log_law_ml_fun <- function(){
      print("bydirection_predicted_log_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df_log_law, 
                bydirection_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_z0_ll_capped") %>% 
        mutate(direction_id = row_number()) 
      
      
    }
    bydirection_predicted_log_law_ml<-bydirection_predicted_log_law_ml_fun()
    
    bydirection_predicted_log_law_transposed_ml_fun <- function(){
      print("bydirection_predicted_log_law_transposed_ml")
      bydirection_predicted_log_law_ml %>% 
        pivot_longer(-direction_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
      
    }
    bydirection_predicted_log_law_transposed_ml<-bydirection_predicted_log_law_transposed_ml_fun()
    
    bydirection_predicted_transposed_ml_fun <- function(){
      print("bydirection_predicted_transposed_ml")
      bydirection_predicted_power_law_transposed_ml %>% 
        left_join(bydirection_predicted_log_law_transposed_ml, 
                  by = c("height", "direction_id")) %>% 
        select(height,direction_id, 
               predicted_wind_speeds_pl,
               predicted_wind_speeds_ll) %>% 
        pivot_longer(-c(height,direction_id), 
                     names_to = "law",
                     values_to = "ws")
    }
    bydirection_predicted_transposed_ml<-bydirection_predicted_transposed_ml_fun()
    
    bydirection_predicted_transposed_filtered_ml_plot_fun <- function(){
      bydirection_predicted_transposed_ml %>% 
        left_join(ws_bydirection %>% 
                    select(direction,direction_id) %>% 
                    unique(),
                  by = "direction_id") 
    }
    bydirection_predicted_transposed_filtered_ml_plot<-bydirection_predicted_transposed_filtered_ml_plot_fun()
    
    plot_all_direction_funcX_fun <- function() {
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }       
      
      direction_threshold <- direction_threshold_rec
      
      plotsx <- c()
      
      i <- 1
      for (d in direction_threshold){
        plotsx[[i]] <- local({
          bydirection_predicted_transposed_filtered_plot %>%
            filter(direction %in% d) -> bydirection_predicted_transposed_filtered
          bydirection_predicted_transposed_filtered_ml_plot %>%
            filter(direction %in% d) -> bydirection_predicted_transposed_filtered_ml
          
          ws_bydirection %>%
            filter(direction %in% d) %>%
            create_bydirection_plot(bydirection_predicted_transposed_filtered, 
                                    bydirection_predicted_transposed_filtered_ml,
                                    heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
                                    new_height,client_mast_name_rec,"ByDirection Plots") 
          
        })
        
        i <- i + 1 
        
      }
      return(plotsx)
      
    }
    plot_all_direction_funcX<-plot_all_direction_funcX_fun()
    
    plot_all_direction_funcY_fun <- function(){ 
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }    
      plotsy <- c()
      plotsy[[1]] <- local({
        
        ws_bydirection %>%
          create_bydirection_plot(bydirection_predicted_transposed_filtered_plot, 
                                  bydirection_predicted_transposed_filtered_ml_plot,
                                  heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
                                  new_height,client_mast_name_rec,"ByDirection Plots") 
      })
      
      
      return(plotsy)
      
    }
    plot_all_direction_funcY<-plot_all_direction_funcY_fun()
    
    tryCatch({
      print("Direction (All Data)")
      DirectionplotsX <- plot_all_direction_funcX
      DirectionplotsY <- plot_all_direction_funcY
      
      direction_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Profile-Plots.png")
      ggsave(direction_location1, plot = DirectionplotsY[[1]] + add_theme_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(direction_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(direction_location1)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      direction_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Profile-Plots.png")
      ggsave(direction_location1, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    }) 
    
    #####################plot 5 by direction reactives ###############################
    
    
    grid_plot_all_direction_funcX_fun <- function() { 
      direction_threshold <- direction_threshold_rec
      plotsx <- c()
      i <- 1
      for (d in direction_threshold){
        plotsx[[i]] <- local({
          ts_master_comb  %>% 
            create_grid_plot_selected_bydirection_max_ht(req(winddata_mean),
                                                         input.alpha,
                                                         input.bin3, 
                                                         d,
                                                         max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByDirection Distribution Plots") 
          
        })
        
        i <- i + 1 
        
      }
      return(plotsx)
      
    }
    grid_plot_all_direction_funcX <-grid_plot_all_direction_funcX_fun()
    
    grid_plot_all_direction_funcY_fun <- function() { 
      direction_threshold <- direction_threshold_rec
      plotsy <- c()
      plotsy[[1]] <- local({ts_master_comb %>%
          create_grid_plot_selected_bydirection_max_ht(req(winddata_mean),
                                                       input.alpha,
                                                       input.bin3, 
                                                       direction_threshold,
                                                       max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByDirection Distribution Plots") 
        
      })
      
      return(plotsy)
      
    }
    grid_plot_all_direction_funcY<-grid_plot_all_direction_funcY_fun()
    
    print("Grid Direction (All Data)")
    tryCatch({
      
      GridDirectionplotsX <- grid_plot_all_direction_funcX
      GridDirectionplotsY <- grid_plot_all_direction_funcY
      
      
      direction_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Distribution-plots.png")
      ggsave(direction_location2, plot = GridDirectionplotsY[[1]] + add_theme_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(direction_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(direction_location2)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      direction_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Direction/",all_combinations_list[i_comb],"/ByDirection-Distribution-plots.png")
      ggsave(direction_location2, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    
    #################################### By Hour Reactives ###################################
    
    byhour_alpha_z0_comb_fun <- function(){
      #print("byhour_alpha_z0_comb")
      
      # input$alpha %>% as.numeric() -> input.alpha
      # input$z0 %>% as.numeric() -> input.z0
      
      data_from_cron_all_comb$by_hour_cron_data %>% 
        mutate(
          byhour_alpha_pl_capped = case_when(
            byhour_alpha_pl < input.alpha[1] ~ input.alpha[1],
            byhour_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ byhour_alpha_pl
          ),
          byhour_z0_ll_capped = case_when(
            byhour_z0_ll < input.z0[1] ~ input.z0[1],
            byhour_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ byhour_z0_ll
          ),
          time_window_id = row_number()
        ) 
    }
    byhour_alpha_z0_comb<-byhour_alpha_z0_comb_fun()
    
    winddata_mean_byhour_comb_fun <- function(){
      #print("winddata_mean_byhour_comb")
      data_from_cron_all_comb$winddata_mean %>% 
        select(-contains("WD")) %>% 
        mutate(hour = date_time %>% hour()) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(req(windsensor_input_comb)), mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(time_window_id = row_number()) 
      
    }
    winddata_mean_byhour_comb<-winddata_mean_byhour_comb_fun()
    
    byhour_winddata_mean_az_comb_fun <- function(){
      #print("byhour_winddata_mean_az_comb")
      winddata_mean_byhour_comb %>% 
        left_join(byhour_alpha_z0_comb, 
                  by = "time_window_id") 
    }
    byhour_winddata_mean_az_comb<-byhour_winddata_mean_az_comb_fun()
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
    
    byhour_predicted_power_law_comb_fun <- function(){
      #print("byhour_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_alpha_pl") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_power_law_comb<-byhour_predicted_power_law_comb_fun()
    
    byhour_predicted_log_law_comb_fun <- function(){
      #print("byhour_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_log_law_comb<-byhour_predicted_log_law_comb_fun()
    
    byhour_master_fun <- function(){
      #print("byhour_master")
      byhour_winddata_mean_az_comb %>% 
        left_join(left_join(byhour_predicted_power_law_comb,
                            byhour_predicted_log_law_comb)) 
    }
    byhour_master<-byhour_master_fun()
    
    byhour_momm_comb_fun <-  function(){
      
      byhour_winddata_mean_az_comb %>%
        select(c(ts,hour,byhour_alpha_pl,byhour_z0_ll))->hourz
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(hour = date_time %>% hour()) -> timeseries_byhour
      
      timeseries_byhour %>%
        left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all
      
      
      vector_mean_pl = c()
      vector_momm_pl = c()
      #get_tab_alldata_power_law(data_for_momm_byhour, req(new_heights)) -> tab_alldata_byhour
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_byhour_all,
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb) %>%
                    parse_number(),
                  "byhour_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_byhour1
        
        timeseries_byhour_all %>%
          left_join(predicted_windspeed_byhour1, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_byhour
        
        data_for_momm_byhour %>%
          select(contains(paste0("ws_pl_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_byhour
        vector_mean_pl <- c(vector_mean_pl, simple_mean_byhour)
        
        get_tab_alldata_power_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
        get_method_momm(tab_alldata_byhour) -> byhour_momm 
        vector_momm_pl <- c(vector_momm_pl, byhour_momm)
      }
      
      
      byhour_momm_vector_pl = tibble("Law" = "power",
                                     "Height [M]" = new_heights,
                                     "Windspeed [m/s]" = vector_mean_pl,
                                     "MoMM [m/s]" = vector_momm_pl)
      
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(hour = date_time %>% hour()) -> timeseries_byhour
      
      timeseries_byhour %>%
        left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all
      
      
      
      
      
      vector_mean_ll = c()
      vector_momm_ll = c()
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_byhour_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "byhour_z0_ll") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_byhour
        
        timeseries_byhour_all %>%
          left_join(predicted_windspeed_byhour, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_byhour
        
        data_for_momm_byhour %>%
          select(contains(paste0("ws_ll_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_byhour
        vector_mean_ll <- c(vector_mean_ll, simple_mean_byhour)
        
        get_tab_alldata_log_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
        get_method_momm(tab_alldata_byhour) -> byhour_momm 
        vector_momm_ll <- c(vector_momm_ll, byhour_momm)
      }
      
      
      
      byhour_momm_vector_ll = tibble("Law" = "log",
                                     "Height [M]" = new_heights,
                                     "Windspeed [m/s]" = vector_mean_ll,
                                     "MoMM [m/s]" = vector_momm_ll)
      
      
      # req(byhour_master()) -> byhour_master
      # byhour_master %>% 
      #   create_value_box_ws(input.select_height ) -> df1
      
      rbind(byhour_momm_vector_pl, byhour_momm_vector_ll) -> byhour_momm_tibble
      
      
    }
    byhour_momm_comb<-byhour_momm_comb_fun()
    
    
    ################################ BY Month Hour Reactives #################################
    windsensor_filter_input_comb_fun <- function(){
      
      #print("windsensor_filter_input")
      data_from_cron_all_comb$winddata_mean0 %>%
        colnames() %>%
        get_ws_for_all_ht() -> filesensors
      comb_sel <- combination_ex
      comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
      
      filesensors %>% 
        enframe() %>% 
        mutate(dig = value %>% parse_number() %>% round(4)) %>% 
        filter(dig %in% hts) %>% 
        mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
        filter(l3 == F) %>% 
        pull(value)
    }
    windsensor_filter_input_comb <- windsensor_filter_input_comb_fun()
    
    winddata_mean_by_month_hour_comb_fun <- function(){
      #print("winddata_mean_by_month_hour")
      data_from_cron_all_comb$winddata_mean %>% 
        mutate(hour = date_time %>% hour()) %>% 
        mutate(month = date_time %>% 
                 lubridate::month(label=TRUE)) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(month,hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
        ungroup() %>% 
        mutate(time_window_id = row_number())
    }
    winddata_mean_by_month_hour_comb<-winddata_mean_by_month_hour_comb_fun()
    
    ws_by_month_hour_comb_fun <- function(){
      #print("ws_by_month_hour")
      input.windspeed_threshold <- 0
      winddata_mean_by_month_hour_comb %>% 
        mutate(across(c(windsensor_filter_input_comb), custom_replace_na_function, input.windspeed_threshold)) %>% 
        drop_na() %>%
        pivot_longer(-c(ts,hour,month,time_window_id), 
                     names_to = "sensor", 
                     values_to = "ws") %>% 
        separate(sensor, 
                 into = c("c1","ht","stat","m","s"), 
                 sep = "_", 
                 convert = TRUE) %>%
        dplyr::select(-c(c1,stat,m,s)) %>%
        filter(ws > 0) %>%
        mutate(x = log(ht),
               yp = log(ws))
    }
    ws_by_month_hour_comb<-ws_by_month_hour_comb_fun()
    
    by_month_hour_models_pl_comb_fun <- function(){
      #print("by_month_hour_models_pl_comb")
      ws_by_month_hour_comb %>% 
        plyr::dlply("time_window_id", function(df) lm(yp ~ x, data = df, na.action=na.omit))
    }
    by_month_hour_models_pl_comb<-by_month_hour_models_pl_comb_fun()
    
    by_month_hour_models_ll_comb_fun <- function(){
      #print("by_month_hour_models_ll_comb")
      ws_by_month_hour_comb %>% 
        plyr::dlply("time_window_id", 
                    function(df) lm(ws ~ x, data = df, na.action=na.omit))
    }
    by_month_hour_models_ll_comb<-by_month_hour_models_ll_comb_fun()
    
    by_month_hour_alpha_pl_comb_fun <- function(){
      #print("by_month_hour_alpha_pl_comb")
      plyr::ldply(by_month_hour_models_pl_comb, coef) %>% 
        select(time_window_id, x)
      #pull(x)
    }
    by_month_hour_alpha_pl_comb<-by_month_hour_alpha_pl_comb_fun()
    
    
    by_month_hour_slope_ll_comb_fun <- function(){
      #print("by_month_hour_slope_ll_comb")
      plyr::ldply(by_month_hour_models_ll_comb, coef) %>% pull(x) 
      
    }
    by_month_hour_slope_ll_comb<-by_month_hour_slope_ll_comb_fun()
    
    by_month_hour_intercept_ll_comb_fun <- function(){
      #print("by_month_hour_intercept_ll_comb")
      plyr::ldply(by_month_hour_models_ll_comb, coef) %>% pull("(Intercept)") 
      
    }
    by_month_hour_intercept_ll_comb<-by_month_hour_intercept_ll_comb_fun()
    
    by_month_hour_z0_ll_comb_fun <- function(){
      #print("by_month_hour_z0_ll_comb")
      exp(-(by_month_hour_intercept_ll_comb/by_month_hour_slope_ll_comb))
    }
    by_month_hour_z0_ll_comb<-by_month_hour_z0_ll_comb_fun()
    
    
    by_month_hour_alpha_z0_comb_fun <- function(){
      #print("by_month_hour_alpha_z0_comb")
      # input$alpha %>% as.numeric() -> input.alpha
      # input$z0 %>% as.numeric() -> input.z0
      
      tibble(by_month_hour_alpha_pl = by_month_hour_alpha_pl_comb$x,
             by_month_hour_z0_ll = by_month_hour_z0_ll_comb,
             by_month_hour_slope_ll = by_month_hour_slope_ll_comb) %>% 
        mutate(
          by_month_hour_alpha_pl_capped = case_when(
            by_month_hour_alpha_pl < input.alpha[1] ~ input.alpha[1],
            by_month_hour_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ by_month_hour_alpha_pl
          ),
          by_month_hour_z0_ll_capped = case_when(
            by_month_hour_z0_ll < input.z0[1] ~ input.z0[1],
            by_month_hour_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ by_month_hour_z0_ll
          ),
          time_window_id = by_month_hour_alpha_pl_comb$time_window_id
        ) 
    }
    by_month_hour_alpha_z0<-by_month_hour_alpha_z0_comb_fun()
    
    winddata_mean_by_month_hour_comb_fun <- function(){
      #print("winddata_mean_by_month_hour")
      data_from_cron_all_comb$winddata_mean %>% 
        mutate(hour = date_time %>% hour()) %>% 
        mutate(month = date_time %>% 
                 lubridate::month(label=TRUE)) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(month,hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
        ungroup() %>% 
        mutate(time_window_id = row_number())
    }
    winddata_mean_by_month_hour_comb<-winddata_mean_by_month_hour_comb_fun()
    
    by_month_hour_winddata_mean_az_comb_fun <- function(){
      #print("by_month_hour_winddata_mean_az_comb")
      winddata_mean_by_month_hour_comb %>% 
        left_join(by_month_hour_alpha_z0, 
                  by = "time_window_id")
    }
    by_month_hour_winddata_mean_az_comb<-by_month_hour_winddata_mean_az_comb_fun()
    
    bymonth_hour_ts_predicted_power_law_for_extrapolation_fun <- function(){
      #print("bymonth_hour_ts_predicted_power_law")
      new_heights %>% 
        map_dfc(predict_monthhour_ws, data_from_cron_all_comb$winddata_mean0,  by_month_hour_winddata_mean_az_comb %>% 
                  dplyr::select(month, hour, by_month_hour_alpha_pl_capped), optimal_heights_rec_comb) -> mhdf
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        bind_cols(mhdf)
      
    }
    bymonth_hour_ts_predicted_power_law_for_extrapolation<-bymonth_hour_ts_predicted_power_law_for_extrapolation_fun()
    
    create_summary_ts(bymonth_hour_ts_predicted_power_law_for_extrapolation %>%
                        rename(ts = date_time)) %>% 
      mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) -> summary_monthhour
    
    summary_monthhour$name %>% 
      map_dfc(momm_calculation, bymonth_hour_ts_predicted_power_law_for_extrapolation) %>% 
      pivot_longer(tidyselect::everything()) %>% 
      rename(momm = value) -> mommmonth_hour
    
    summary_monthhour %>% 
      left_join(mommmonth_hour) %>% 
      mutate(Method = "Month Hour") %>% 
      mutate(`Height [M]` = name %>% parse_number()) %>% 
      dplyr::select(-name) %>% 
      rename(Law = rowname,
             `MoMM [m/s]` = momm,
             `Windspeed [m/s]` = mean_ws) %>% 
      dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_monthhour_table
    
    by_month_hour_predicted_power_law_fun <- function(){
      print("by_month_hour_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                by_month_hour_winddata_mean_az_comb, 
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "by_month_hour_alpha_pl") %>% 
        mutate(time_window_id = row_number()) 
    }
    by_month_hour_predicted_power_law <- by_month_hour_predicted_power_law_fun()
    
    by_month_hour_predicted_log_law_fun <- function(){
      print("by_month_hour_predicted_log_law")
      
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                by_month_hour_winddata_mean_az_comb %>% ungroup(),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "by_month_hour_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    by_month_hour_predicted_log_law <- by_month_hour_predicted_log_law_fun()
    
    by_month_hour_master_fun <- function(){
      print("by_month_hour_master")
      by_month_hour_winddata_mean_az_comb %>% 
        left_join(left_join(by_month_hour_predicted_power_law,
                            by_month_hour_predicted_log_law)) -> extract 
      
      extract %>%
        select(all_of(starts_with(windsensor_filter_input_comb))) %>% max(na.rm = T) %>% floor()-> max_limit_windspeed_thres
      max_val_slider <- max_limit_windspeed_thres
      
      return(extract)
    }
    by_month_hour_master <- by_month_hour_master_fun()
    
    # by hour download plots reactives ============
    diurnal_master_plot_fun <- function(){
      print("diurnal_master_plot")
      max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table
      byhour_master %>% 
        create_diurnal_master(max_height_sensor_name_optimal_table) -> diurnal_master
      diurnal_master %>% 
        create_diurnal_plot(client_mast_name_rec,"ByHour Diurnal Plot")
    }
    diurnal_master_plot <- diurnal_master_plot_fun()
    
    powerlaw_exponent_fun <- function(){
      
      create_power_law_exponent_vs_hour(byhour_winddata_mean_az_comb, 
                                        by_month_hour_winddata_mean_az_comb,client_mast_name_rec,
                                        "Wind Shear Profile")
    }
    powerlaw_exponent <- powerlaw_exponent_fun()
    
    hour_threshold_rec_fun <- function(){
      print("hour threshold")
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols 
      print(1)
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data 
      print(2)  
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0  -> df
        
        if(input.drop_na_check == T){
          df %>% 
            drop_na(-c(contains("wd"))) -> df
        } 
        
        df %>%
          get_hour_threshold_table(windsensor_input_comb) -> hour_threshold_table 
        
        hour_threshold_table %>% 
          get_hour_threshold(0) %>% as.vector() 
      } else {
        NA
      }
    }
    hour_threshold_rec <- hour_threshold_rec_fun()
    
    winddata_mean_byhour_fun <- function(){
      print("winddata_mean_byhour")
      winddata_mean %>% 
        select(-contains("WD")) %>% 
        mutate(hour = date_time %>% hour()) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(time_window_id = row_number()) 
      
    }
    winddata_mean_byhour <- winddata_mean_byhour_fun()
    
    ws_byhour_fun <- function(){
      print("ws_byhour")
      winddata_mean_byhour %>% 
        pivot_longer(-c(ts,hour,time_window_id), 
                     names_to = "sensor", 
                     values_to = "ws") %>% 
        separate(sensor, 
                 into = c("c1","ht","stat","m","s"), 
                 sep = "_", 
                 convert = TRUE) %>%
        dplyr::select(-c(c1,stat,m,s)) %>% 
        filter(ws > 0) %>%
        mutate(x = log(ht),
               yp = log(ws)) 
    }
    ws_byhour <- ws_byhour_fun()
    
    byhour_predicted_power_law_ml_fun <- function(){
      print("byhour_predicted_power_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_alpha_pl_capped") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_power_law_ml <- byhour_predicted_power_law_ml_fun()
    
    byhour_predicted_power_law_transposed_ml_fun <- function(){
      print("byhour_predicted_power_law_transposed_ml")
      byhour_predicted_power_law_ml %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    byhour_predicted_power_law_transposed_ml <- byhour_predicted_power_law_transposed_ml_fun()
    
    byhour_predicted_log_law_ml_fun <- function(){
      print("byhour_predicted_log_law_ml")
      heights_rec %>% 
        map_dfc(add_col_to_df_log_law, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_z0_ll_capped") %>% 
        mutate(time_window_id = row_number()) 
    }
    byhour_predicted_log_law_ml <- byhour_predicted_log_law_ml_fun()
    
    byhour_predicted_log_law_transposed_ml_fun <- function(){
      print("byhour_predicted_log_law_transposed_ml")
      byhour_predicted_log_law_ml %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    byhour_predicted_log_law_transposed_ml <- byhour_predicted_log_law_transposed_ml_fun()
    
    
    byhour_predicted_transposed_ml_fun <- function(){
      print("byhour_predicted_transposed_ml")
      byhour_predicted_power_law_transposed_ml %>% 
        left_join(byhour_predicted_log_law_transposed_ml, 
                  by = c("height", "time_window_id")) %>% 
        select(height,time_window_id, 
               predicted_wind_speeds_pl,
               predicted_wind_speeds_ll) %>% 
        pivot_longer(-c("height","time_window_id"),
                     names_to = "law",
                     values_to = "ws")
    }
    byhour_predicted_transposed_ml <- byhour_predicted_transposed_ml_fun()
    
    byhour_predicted_log_law_fun <- function(){
      print("byhour_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_log_law <- byhour_predicted_log_law_fun()
    
    
    byhour_predicted_power_law_fun <- function(){
      print("byhour_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_alpha_pl") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_power_law <- byhour_predicted_power_law_fun()
    
    byhour_predicted_power_law_transposed_fun <- function(){
      print("byhour_predicted_power_law_transposed")
      byhour_predicted_power_law %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_pl") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number())
    }
    byhour_predicted_power_law_transposed <- byhour_predicted_power_law_transposed_fun()
    
    byhour_predicted_log_law_transposed_fun <- function(){
      print("byhour_predicted_log_law_transposed")
      byhour_predicted_log_law %>% 
        pivot_longer(-time_window_id,
                     names_to = "synthetic_sensors", 
                     values_to = "predicted_wind_speeds_ll") %>% 
        mutate(height = synthetic_sensors %>% 
                 parse_number()) 
    }
    byhour_predicted_log_law_transposed <- byhour_predicted_log_law_transposed_fun()
    
    byhour_predicted_transposed_fun <- function(){
      print("byhour_predicted_transposed")
      byhour_predicted_power_law_transposed %>% 
        left_join(byhour_predicted_log_law_transposed, 
                  by = c("height", "time_window_id")) %>% 
        select(height,time_window_id, 
               predicted_wind_speeds_pl,
               predicted_wind_speeds_ll) %>% 
        pivot_longer(-c("height","time_window_id"),
                     names_to = "law",
                     values_to = "ws") 
    }
    byhour_predicted_transposed <- byhour_predicted_transposed_fun()
    
    
    
    
    byhour_predicted_transposed_filtered_plot_fun <- function() {
      byhour_predicted_transposed %>% 
        left_join(ws_byhour %>% 
                    select(hour,time_window_id) %>% 
                    unique(),
                  by = "time_window_id") %>% 
        mutate(law = law %>% 
                 factor() %>% 
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll"))
      
    }
    byhour_predicted_transposed_filtered_plot <- byhour_predicted_transposed_filtered_plot_fun()
    
    byhour_predicted_transposed_filtered_ml_plot_fun <- function(){
      byhour_predicted_transposed_ml %>% 
        left_join(ws_byhour %>% 
                    select(hour,time_window_id) %>% 
                    unique(),
                  by = "time_window_id") %>% 
        mutate(law = law %>% 
                 factor() %>% 
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll"))  
    }
    byhour_predicted_transposed_filtered_ml_plot <- byhour_predicted_transposed_filtered_ml_plot_fun()
    
    plot_all_hour_funcX <- function() {
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }       
      
      hour_threshold <- hour_threshold_rec
      
      plotsx <- c()
      
      i <- 1
      for (h in hour_threshold){
        plotsx[[i]] <- local({
          byhour_predicted_transposed_filtered_plot %>%
            mutate(hour = hour %>% factor()) %>%
            filter(hour %in% h) -> byhour_predicted_transposed_filtered
          byhour_predicted_transposed_filtered_ml_plot %>%
            mutate(hour = hour %>% factor()) %>%
            filter(hour %in% h) -> byhour_predicted_transposed_ml_filtered
          
          ws_byhour %>%
            filter(hour %in% h) %>%
            mutate(hour = hour %>% factor()) %>%
            create_byhour_plot(byhour_predicted_transposed_filtered,
                               byhour_predicted_transposed_ml_filtered,
                               heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
                               new_height,client_mast_name_rec,"ByHour Plots")  
          
        })
        
        i <- i + 1 
        
      }
      return(plotsx)
      
    }
    
    
    plot_all_hour_funcY <- function() { 
      if(is.na(new_heights)){
        new_height <- 0
      }else{
        new_height <- new_heights
      }    
      plotsy <- c()
      plotsy[[1]] <- local({
        
        ws_byhour %>%
          mutate(hour = hour %>% factor()) %>% 
          create_byhour_plot(byhour_predicted_transposed_filtered_plot,
                             byhour_predicted_transposed_filtered_ml_plot,
                             heights_rec,hts_for_computation_reactive_comb %>% as.numeric(),
                             new_height,client_mast_name_rec,"ByHour Plots") 
      })
      
      
      return(plotsy)
      
    }
    grid_plot_all_hour_funcX <- function() { 
      hour_threshold <- hour_threshold_rec
      plotsx <- c()
      i <- 1
      for (h in hour_threshold){
        plotsx[[i]] <- local({
          ts_master_comb  %>% 
            create_grid_plot_selected_byhour_max_ht(input.bin_frequency_byhour,
                                                    input.alpha,
                                                    h,
                                                    max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByHour Distribution Plots") 
        })
        
        i <- i + 1 
        
      }
      return(plotsx)
      
    }
    
    grid_plot_all_hour_funcY <- function() { 
      hour_threshold <- hour_threshold_rec
      plotsy <- c()
      plotsy[[1]] <- local({ts_master_comb  %>%
          create_grid_plot_selected_byhour_max_ht(input.bin_frequency_byhour,
                                                  input.alpha,
                                                  hour_threshold,
                                                  max_height_sensor_name_optimal_table_rec,client_mast_name_rec,"ByHour Distribution Plots")
      })
      
      return(plotsy)
      
    }
    
    
    dir.create(paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb]))
    
    tryCatch({
      hour_diurnal_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Diurnal-Shear-Plot.png")
      ggsave(hour_diurnal_plot_location,plot = diurnal_master_plot + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(hour_diurnal_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(hour_diurnal_plot_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      hour_diurnal_plot_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Diurnal-Shear-Plot.png")
      ggsave(hour_diurnal_plot_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    
    tryCatch({
      hour_shear_profile_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Monthly-Diurnal-Profiles.png")
      ggsave(hour_shear_profile_location,plot = powerlaw_exponent + add_theme_plot,width = 20,height = 10,units = "in",dpi = 100)
      add_logo(hour_shear_profile_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(hour_shear_profile_location)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      hour_shear_profile_location <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Monthly-Diurnal-Profiles.png")
      ggsave(hour_shear_profile_location, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    
    tryCatch({
      print("Hour (All Data)")
      HourplotsX <- plot_all_hour_funcX()
      HourplotsY <- plot_all_hour_funcY()
      hour_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Shear-Profile-Plots.png")
      ggsave(hour_location1, plot = HourplotsY[[1]] + add_theme_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(hour_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(hour_location1)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      hour_location1 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Shear-Profile-Plots.png")
      ggsave(hour_location1, plot = no_data_plot(),
             width = 20,height = 10,units = "in",dpi = 100)
    })
    tryCatch({
      print("Grid Hour (All Data)")
      GridHourplotsX <- grid_plot_all_hour_funcX()
      GridHourplotsY <- grid_plot_all_hour_funcY()
      
      hour_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Distribution-Plots.png")
      ggsave(hour_location2, plot = GridHourplotsY[[1]] + add_theme_plot,
             width = 30,height = 20,units = "in",dpi = 200)
      add_logo(hour_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(hour_location2)
    },error = function(e){
      cat("ERROR :",conditionMessage(e), "\n")
      hour_location2 <- paste0(session.token,"/Shear Analysis/01 Plots/Hour/",all_combinations_list[i_comb],"/ByHour-Distribution-Plots.png")
      ggsave(hour_location2, plot = no_data_plot(),
             width = 30,height = 20,units = "in",dpi = 200)  
    })
    
    ############################### Merging the Data into Single Dataframe ########################################################################
    
    
    const_momm_comb %>% 
      mutate(Method = "Constant") -> final_constant_table
    
    bymonth_momm_comb %>%
      mutate(Method = "Month") -> final_month_table
    
    bydirection_momm_comb %>%
      mutate(Method = "Direction") %>%
      filter(Law == "power") -> final_direction_table
    
    byhour_momm_comb %>%
      mutate(Method = "Hour") -> final_hour_table
    
    bind_rows(final_ts_table,
              final_constant_table,
              final_month_table,
              final_hour_table,
              final_monthhour_table,
              final_direction_table) -> new_master_tab
    
    new_master_tab %>% 
      mutate(Combination = all_combinations_list[i_comb])  -> comb_tibble
    bind_rows(all_comb_extrapolation_temp, comb_tibble) -> all_comb_extrapolation_temp
    
    all_comb_extrapolation_temp -> all_comb_extrapolation_comb
    
    ############### REPORT TABLES DATA ###############################
    
    # by constant report table ==============
    
    constant_master_comb %>% 
      dplyr::select(c("constant_alpha_pl","constant_z0_ll")) %>% 
      mutate(constant_alpha_pl = constant_alpha_pl %>% round(4)%>% format(nsmall = 3)) %>%
      mutate(constant_z0_ll= constant_z0_ll %>%  round(4)%>% format(nsmall = 4)) %>% 
      rename("Power Law Shear Alpha" = constant_alpha_pl ,
             "z0 [m]" = constant_z0_ll) %>% 
      mutate(Combination = all_combinations_list[i_comb]) -> constant_report_temp
    
    bind_rows(constant_report, constant_report_temp) -> constant_report
    
    
    #by month report ======
    bymonth_master_comb %>% 
      dplyr::select(c("month","bymonth_alpha_pl_capped","bymonth_z0_ll_capped")) %>% 
      mutate(bymonth_alpha_pl_capped = bymonth_alpha_pl_capped %>% round(4)%>% format(nsmall = 3)) %>%
      mutate(bymonth_z0_ll_capped= bymonth_z0_ll_capped %>%  round(4)%>% format(nsmall = 4)) %>% 
      rename("Month" = month,
             "Power Law Shear Alpha" = bymonth_alpha_pl_capped,
             "z0 [m]" = bymonth_z0_ll_capped) %>% 
      mutate(Combination = all_combinations_list[i_comb]) -> bymonth_report_temp
    
    bind_rows(bymonth_report, bymonth_report_temp) -> bymonth_report
    
    #by hour report table ========
    
    byhour_master %>% 
      dplyr::select(c("hour","byhour_alpha_pl_capped","byhour_z0_ll_capped")) %>% 
      dplyr::mutate(byhour_alpha_pl_capped = byhour_alpha_pl_capped %>% round(4)%>% format(nsmall = 3)) %>%
      dplyr::mutate(byhour_z0_ll_capped = byhour_z0_ll_capped %>%  round(4) %>% format(nsmall = 3)) %>% 
      rename("Hour" = hour,
             "Power Law Shear Alpha" = byhour_alpha_pl_capped,
             "z0 [m]" = byhour_z0_ll_capped) %>% 
      mutate(Combination = all_combinations_list[i_comb]) -> byhour_report_temp
    
    bind_rows(byhour_report, byhour_report_temp) -> byhour_report
    # by direction table ============
    create_table_direction_vs_power_law_exponent(bydirection_master)  %>% 
      mutate(Combination = all_combinations_list[i_comb]) -> powerlawtable_report_temp
    
    bind_rows(powerlawtable_report, powerlawtable_report_temp) -> powerlawtable_report
    # by month hour table ============
    
    by_month_hour_master %>% 
      create_alpha_z0_master() -> alpha_z0_master
    
    alpha_z0_master %>%
      create_matrix_alpha_filtered_report(month_threshold_rec,hour_threshold_rec)  %>% 
      mutate(Combination = all_combinations_list[i_comb]) -> matrix_alpha_filtered_report
    
    bind_rows(bymonth_hour_report, matrix_alpha_filtered_report) -> bymonth_hour_report
    
    
    
    client_mast_name_rec %>%
      str_replace_all(" - ","_") %>%
      str_replace_all("-","_") %>%
      str_replace_all(" ","_") %>% 
      str_split("_") %>% unlist() -> systems_name
    loc <- systems_name %>% str_detect("Exported") %>% which()
    if(is_empty(loc)){
      systems_name %>% glue_collapse(sep = " ") -> systems_name
    } else {
      systems_name[1:loc-1] %>% glue_collapse(sep = " ") -> systems_name  
    }
    
    ########################## TABLES (EXCEL SHEETS) ###########################
    dir.create(paste0(session.token,"/Shear Analysis/03 Tables/",all_combinations_list[i_comb]))
    
    table_name_style <- createStyle(
      fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
      # textDecoration = "bold", 
      wrapText = T
    )
    table_header_style <- createStyle(
      # textDecoration = "bold", 
      fontSize = 12, fontColour = "#FFFFFF",
      halign = "center", wrapText = T, fgFill = "#3c1759",valign = "center"
    )
    
    table_data_style <- createStyle(
      fontSize = 12, fontColour = "black",
      halign = "center", wrapText = T,valign = "center"
    )
    
    bydirection_master_checked_fun <- function(){
      print("bydirection_master_checked")
      if(nrow(wdcheck)!=0){
        bydirection_master
      }else{
        tibble(x="No WD sensor")
      }
    }
    bydirection_master_checked <- bydirection_master_checked_fun()
    
    sum_selected_fun <- function(){
      print("Selected Summary")
      tryCatch({
        
        new_master_tab %>% 
          dplyr::select(c("Law","Method")) %>% 
          unique() %>% 
          # slice(checkbox_data) %>% 
          mutate(var = paste0(Law,"-",Method)) %>% pull(var) -> methods_selected
        
        new_master_tab %>% 
          mutate(var = paste0(Law,"-",Method)) %>% 
          filter(var %in% methods_selected) %>%
          dplyr::select("Law","Method",`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`) %>% # -> a1
          arrange(`Height [M]`) -> a1
      },error=function(e) {
        print("Selected Summary Failed")
        cat("ERROR :",conditionMessage(e), "\n")
        
        
      })
    }
    sum_selected <- sum_selected_fun()
    
    
    withProgress(message = "Generating Tables. Please wait...", {
      
      print("report_plots_table_download")
      
      {
        time_stamp_method <- ts_master_comb%>% select(date_time,ts_alpha_pl,ts_z0_ll) %>% mutate(ts_alpha_pl = round(ts_alpha_pl,4))
        colnames(time_stamp_method) <- c("Date Time","Alpha","Z0")
        wb <- createWorkbook("Summarized Workbook")
        
        addWorksheet(wb,'Configuration')
        addWorksheet(wb,'Summary')
        addWorksheet(wb,'Alpha Z0 Timestamp Method')
        addWorksheet(wb,'Alpha Other Methods')
        addWorksheet(wb,'Z0 Other Methods')
        table_name_style <- createStyle(
          fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
          # textDecoration = "bold", 
          wrapText = T
        )
        table_header_style <- createStyle(
          # textDecoration = "bold", 
          fontSize = 12, fontColour = "#FFFFFF",
          halign = "center", wrapText = T, fgFill = "#3c1759"
        )
        
        curr_row <- 4
        curr_col <- 2
        if (!is.null(time_stamp_method)) {
          
          mergeCells(wb, "Alpha Z0 Timestamp Method", curr_col:(curr_col+ncol(time_stamp_method)-1), curr_row)
          writeData(wb, "Alpha Z0 Timestamp Method", 'Timeseries Alpha', startCol = curr_col,
                    startRow = curr_row)
          writeData(wb, "Alpha Z0 Timestamp Method", time_stamp_method, startCol = curr_col,
                    startRow = curr_row + 2, headerStyle = table_header_style)
          
          curr_col <- curr_col + ncol(time_stamp_method) + 1
          addStyle(wb,"Alpha Z0 Timestamp Method",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
          setColWidths(wb,3, cols = 1:curr_col, widths = 11)
          
        }
        
        table_alpha <- list()
        
        table_alpha[['constant']] = constant_master_comb %>% select(constant_alpha_pl) %>% rename( Alpha = constant_alpha_pl)%>% mutate_if(is.numeric, round, digits=4)
        table_alpha[['month']] = bymonth_master_comb %>% select(month , bymonth_alpha_pl) %>% rename (Alpha = bymonth_alpha_pl,Month = month) %>% mutate_if(is.numeric, round, digits=4)
        table_alpha[['hour']] = byhour_master %>% select(hour,byhour_alpha_pl) %>% rename(Alpha = byhour_alpha_pl,Hour = hour) %>% mutate_if(is.numeric, round, digits=4)
        table_alpha[['direction']] = bydirection_master_checked %>% na.omit() %>% select(direction,bydirection_alpha_pl)%>% rename(Alpha = bydirection_alpha_pl,Direction = direction) %>% mutate_if(is.numeric, round, digits=4)
        table_alpha[['month hour']] = by_month_hour_master %>% select(month,hour,by_month_hour_alpha_pl) %>% rename(Alpha = by_month_hour_alpha_pl,Hour = hour,Month = month)%>% pivot_wider(names_from = Month,values_from = Alpha) %>% mutate_if(is.numeric, round, digits=4)
        for (i in seq_along(table_alpha)) {
          if (is.null(table_alpha[[i]])) {
            print("Not printing a table since it's NULL")
          }
          else {
            mergeCells(wb, "Alpha Other Methods", curr_col:(curr_col+ncol(table_alpha[[i]])-1), curr_row)
            writeData(wb, "Alpha Other Methods", toupper(names(table_alpha)[i]), startCol = curr_col,
                      startRow = curr_row)
            writeData(wb, "Alpha Other Methods", table_alpha[[i]], startCol = curr_col,
                      startRow = curr_row + 2, headerStyle = table_header_style)
            
            
            curr_col <- curr_col + ncol(table_alpha[[i]]) + 1
          }
        }
        
        addStyle(wb,"Alpha Other Methods",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
        setColWidths(wb,4, cols = 1:curr_col, widths = 11)
        
        
        
        config <- configutation_selected %>% rename(`Parameters:` = Param)
        
        
        curr_row <- 4
        curr_col <- 2
        if (!is.null(config)) {
          
          mergeCells(wb, "Configuration", curr_col:(curr_col+ncol(config)-1), curr_row)
          writeData(wb, "Configuration", 'Configuration', startCol = curr_col,
                    startRow = curr_row)
          writeData(wb, "Configuration", config, startCol = curr_col,
                    startRow = curr_row + 2, headerStyle = table_header_style)
          
          curr_col <- curr_col + ncol(config) + 1
          addStyle(wb,"Configuration",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
          setColWidths(wb,1, cols = 1:curr_col, widths = 11)
          
        }
        
        curr_row <- 4
        curr_col <- 2
        
        table_z0 <- list()
        
        
        table_z0[['constant']] = constant_master_comb %>% select(constant_z0_ll) %>% rename( Z0 = constant_z0_ll)
        table_z0[['month']] = bymonth_master_comb %>% select(month , bymonth_z0_ll) %>% rename (Z0 = bymonth_z0_ll,Month = month)
        table_z0[['hour']] = byhour_master %>% select(hour,byhour_z0_ll ) %>% rename(Z0 = byhour_z0_ll ,Hour = hour)
        table_z0[['direction']] = bydirection_master_checked %>% na.omit() %>% select(direction,bydirection_z0_ll )%>% rename(Z0 = bydirection_z0_ll,Direction = direction)
        table_z0[['month hour']] = by_month_hour_master %>% select(month,hour,by_month_hour_z0_ll) %>% rename(Z0 = by_month_hour_z0_ll,Hour = hour,Month = month)%>% pivot_wider(names_from = Month,values_from = Z0)
        
        
        for (i in seq_along(table_z0)) {
          if (is.null(table_z0[[i]])) {
            print("Not printing a table since it's NULL")
          }
          else {
            mergeCells(wb, "Z0 Other Methods", curr_col:(curr_col+ncol(table_z0[[i]])-1), curr_row)
            writeData(wb, "Z0 Other Methods", toupper(names(table_z0)[i]), startCol = curr_col,
                      startRow = curr_row)
            writeData(wb, "Z0 Other Methods", table_z0[[i]], startCol = curr_col,
                      startRow = curr_row + 2, headerStyle = table_header_style)
            
            curr_col <- curr_col + ncol(table_z0[[i]]) + 1
          }
        }
        
        addStyle(wb,"Z0 Other Methods",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
        setColWidths(wb,5, cols = 1:curr_col, widths = 11)
        
        curr_row <- 4
        curr_col <- 2
        
        summary_table <- list()
        
        summary_table[['Summary']] <- new_master_tab %>% select(Law,Method,`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`)%>% rename(`Height [m]` = `Height [M]`,`Mean Wind Speed [m/s]` = `Windspeed [m/s]`) %>% arrange(`Height [m]`) %>% mutate_if(is.numeric,round,4)
        
        summary_table[['Selected Summary']] <- sum_selected %>% mutate_if(is.numeric,round,4) %>% rename(`Height [m]` = `Height [M]`,`Mean Wind Speed [m/s]` = `Windspeed [m/s]`)
        for (i in seq_along(summary_table)) {
          if (is.null(summary_table[[i]])) {
            print("Not printing a table since it's NULL")
          }
          else {
            mergeCells(wb, "Summary", curr_col:(curr_col+ncol(summary_table[[i]])-1), curr_row)
            writeData(wb, "Summary", toupper(names(summary_table)[i]), startCol = curr_col,
                      startRow = curr_row)
            writeData(wb, "Summary", summary_table[[i]], startCol = curr_col,
                      startRow = curr_row + 2, headerStyle = table_header_style)
            
            
            curr_col <- curr_col + ncol(summary_table[[i]]) + 1
          }
        }
        new_heights -> target_heights
        length(target_heights)->row_size
        print("Line #8200")
        addStyle(wb,"Summary",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
        addStyle(wb,"Summary",table_data_style,((curr_row+3):(row_size*20)) ,1:(curr_col-2), gridExpand = T)
        setColWidths(wb,2, cols = 1:curr_col, widths = "18")
        saveWorkbook(wb, file = paste0(session.token,"/Shear Analysis/03 Tables/",all_combinations_list[i_comb],"/",systems_name,"-Shear-Summary-Alpha-Z0.xlsx"),
                     overwrite = TRUE)
      }
      
      ts_master_comb %>%
        select(-(c('time_window_id.x','ts_slope_ll','time_window_id.y','ts','ts_u_star','time_window_id','ts_alpha_pl','ts_z0_ll'))) %>%
        rename(Alpha = ts_alpha_pl_capped,Z0 = ts_z0_ll_capped, `Date/Time` = date_time) %>%
        mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
        mutate(Alpha = Alpha %>%  round(4)) %>%
        mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>% 
        mutate(WD = WD %>%  round(1)) %>%
        rename("WD[\u00b0]" = WD) %>% 
        mutate_at( vars( starts_with("ws_") ), 
                   funs( if_else( is.na(.), 0, .) ) )-> sheet1
      
      colnames(sheet1) <- gsub("_m_s"," [m/s]",colnames(sheet1))
      
      constant_master_comb %>%
        select(-(c('ts','time_window_id','constant_slope_ll','constant_alpha_pl','constant_z0_ll'))) %>%
        rename(Alpha = constant_alpha_pl_capped,Z0 = constant_z0_ll_capped) %>%
        mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
        mutate(Alpha = Alpha %>%  round(4)) %>%
        mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>% 
        mutate_at( vars( starts_with("ws_") ), 
                   funs( if_else( is.na(.), 0, .) ) )-> sheet2
      
      colnames(sheet2) <- gsub("_m_s"," [m/s]",colnames(sheet2))
      print("Line #8225")
      bymonth_master_comb %>%
        select(-(c('ts','time_window_id','bymonth_slope_ll','bymonth_alpha_pl','bymonth_z0_ll'))) %>%
        rename(Alpha = bymonth_alpha_pl_capped, Z0 = bymonth_z0_ll_capped) %>%
        mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
        mutate(Alpha = Alpha %>%  round(4)) %>%
        mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>% 
        mutate_at( vars( starts_with("ws_") ), 
                   funs( if_else( is.na(.), 0, .) ) )-> sheet3
      
      colnames(sheet3) <- gsub("_m_s"," [m/s]",colnames(sheet3))
      
      byhour_master%>%
        select(-(c('ts','time_window_id','byhour_slope_ll','byhour_alpha_pl','byhour_z0_ll'))) %>%
        rename(Alpha = byhour_alpha_pl_capped , Z0 = byhour_z0_ll_capped) %>%
        mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
        mutate(Alpha = Alpha %>%  round(4)) %>%
        mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
        mutate_at( vars( starts_with("ws_") ), 
                   funs( if_else( is.na(.), 0, .) ) )-> sheet4
      
      colnames(sheet4) <- gsub("_m_s"," [m/s]",colnames(sheet4))
      
      by_month_hour_master %>%
        select(-(c('ts','time_window_id','by_month_hour_slope_ll','by_month_hour_alpha_pl','by_month_hour_z0_ll'))) %>%
        rename(Alpha = by_month_hour_alpha_pl_capped , Z0 = by_month_hour_z0_ll_capped) %>%
        mutate_at(vars(starts_with('ws')),funs(round(.,3)))%>%
        mutate(Alpha = Alpha %>%  round(4)) %>%
        mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
        mutate_at( vars( starts_with("ws_") ), 
                   funs( if_else( is.na(.), 0, .) ) )-> sheet5
      print("Line #8250")
      colnames(sheet5) <- gsub("_m_s"," [m/s]",colnames(sheet5))
      
      bydirection_master_checked %>% 
        select(-(c('ts','direction_id','bydirection_slope_ll','bydirection_alpha_pl','bydirection_z0_ll'))) %>%
        rename(Alpha = bydirection_alpha_pl_capped , Z0 = bydirection_z0_ll_capped) %>%
        mutate_at(vars(starts_with('ws')),funs(round(.,3)))%>%
        mutate(Alpha = Alpha %>%  round(4)) %>%
        mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
        drop_na(direction) %>% 
        mutate_at( vars( starts_with("ws_") ), 
                   funs( if_else( is.na(.), 0, .) ) )-> sheet6
      colnames(sheet6) <- gsub("_m_s"," [m/s]",colnames(sheet6))
      
      sheet6[!grepl("NA",sheet6$direction),] -> sheet6
      
      print("Line #8275")
      wb <- createWorkbook(paste0("Summary Table"))
      
      headerStyle <- createStyle(fontSize = 12,
                                 fontColour = "#FFFFFF",
                                 halign = "center",
                                 fgFill = "#361752",
                                 border="TopBottom",
                                 borderColour = "#000000")
      
      addWorksheet(wb, "Time Series", gridLines = FALSE)
      writeData(wb, sheet = 1, sheet1, rowNames = TRUE)
      setColWidths(wb, 1, cols = 2:(ncol(sheet1)+1), widths = 20)
      addStyle(wb, sheet = 1, headerStyle, rows = 1, cols = 1:(ncol(sheet1)+1), gridExpand = TRUE)
      
      addWorksheet(wb, "Constant", gridLines = FALSE)
      writeData(wb, sheet = 2, sheet2, rowNames = TRUE)
      setColWidths(wb, 2, cols = 2:(ncol(sheet2)+1), widths = 20)
      addStyle(wb, sheet = 2, headerStyle, rows = 1, cols = 1:(ncol(sheet2)+1), gridExpand = TRUE)
      
      addWorksheet(wb, "By Month", gridLines = FALSE)
      writeData(wb, sheet = 3, sheet3, rowNames = TRUE)
      setColWidths(wb, 3, cols = 3:(ncol(sheet3)+1), widths = 20)
      addStyle(wb, sheet = 3, headerStyle, rows = 1, cols = 1:(ncol(sheet3)+1), gridExpand = TRUE)
      
      addWorksheet(wb, "By Hour", gridLines = FALSE)
      writeData(wb, sheet = 4, sheet4, rowNames = TRUE)
      setColWidths(wb, 4, cols = 3:(ncol(sheet4)+1), widths = 20)
      addStyle(wb, sheet = 4, headerStyle, rows = 1, cols = 1:(ncol(sheet4)+1), gridExpand = TRUE)
      
      addWorksheet(wb, "By Hour and Month", gridLines = FALSE)
      writeData(wb, sheet = 5, sheet5, rowNames = TRUE)
      setColWidths(wb, 5, cols = 4:(ncol(sheet5)+1), widths = 20)
      addStyle(wb, sheet = 5, headerStyle, rows = 1, cols = 1:(ncol(sheet5)+1), gridExpand = TRUE)
      
      addWorksheet(wb, "By Direction", gridLines = FALSE)
      writeData(wb, sheet = 6, sheet6, rowNames = TRUE)
      setColWidths(wb, 6, cols = 4:(ncol(sheet6)+1), widths = 20)
      addStyle(wb, sheet = 6, headerStyle, rows = 1, cols = 1:(ncol(sheet6)+1), gridExpand = TRUE)
      
      saveWorkbook(wb, file = paste0(session.token,"/Shear Analysis/03 Tables/",all_combinations_list[i_comb],"/",systems_name,"-Shear-All-Method-Data.xlsx"),
                   overwrite = TRUE)
      
      # colors <- c("lightblue", "lightgreen", "lightyellow", "lightpink", "lavender", "lightgrey")
      
      colors <- c("#DDEBF7", "#DDEBF7", "#E2EFDA", "#DDEBF7", "#FCE4D6", "lightgrey")
      
      # Define alternating styles for datasets
      data_styles <- lapply(colors, function(color) createStyle(
        fgFill = color,
        fontSize = 10, 
        fontColour = "black", 
        halign = "center", fontName = "Poppins"
      )
      )
      
      data_styles_ts <- lapply(colors, function(color) createStyle(
        fgFill = color,
        fontSize = 10, 
        fontColour = "black", 
        halign = "center", fontName = "Poppins", numFmt = "yyyy-mm-dd hh:mm:ss"
      )
      )
      
      if(all_combinations_list[i_comb] %>% nchar() > 31){
        components <- unlist(strsplit(all_combinations_list[i_comb], "_"))
        paste(components[1], components[2], "...", components[(length(components)-1)], components[length(components)], sep = "_") -> new_sheet_name
      }else{
        all_combinations_list[i_comb] -> new_sheet_name
      }
      
      
      addWorksheet(wb1,new_sheet_name)
      interval <- 4
      start_col <- 1
      sheet2 %>%
        select(-matches("ws_pl|ws_ll"))->sheet2
      sheet4 %>% 
        select(-matches("ws_pl|ws_ll"))->sheet4
      sheet5 %>%
        select(-matches("ws_pl|ws_ll"))->sheet5
      sheet6 %>% 
        select(-matches("ws_pl|ws_ll"))->sheet6
      sheet3 %>% 
        select(-matches("ws_pl|ws_ll"))->sheet3
      # sheet1 %>% 
      #   select(-matches("ws_pl|ws_ll"))->sheet1
      
      sheet2 %>% 
        colnames() -> combination_new
      combination_new[1:(length(combination_new) - 2)] -> combination_new
      
      momm <- c()
      for(iter in combination_new){
        momm[[length(momm) + 1]] <- sheet2[iter] %>% pull(iter)
      }
      
      vardf <- tibble(
        sensor = combination_new,
        alpha = rep(sheet2$Alpha, length(combination_new)),
        z0 = rep(sheet2$Z0, length(combination_new))
      )
      
      vardf %>% 
        mutate(height = as.numeric(str_extract(sensor, "\\d+"))) %>% 
        mutate(momm = momm) %>% 
        set_names(c("Sensor","Alpha","Z0","Height","MOMM")) %>% 
        select("Sensor","Height","MOMM","Alpha","Z0") -> sheet2
      
      
      tab_header_names <-c("Constant", "By Month", "By Hour", "By Direction", "By Month and Hour", "Timestamp")
      
      sheet5 %>% distinct(month) %>% pull(month) %>% as.character() -> month_name
      sheet5 %>% 
        select(starts_with("ws"), "Alpha") %>% colnames() -> sensor_colname
      
      
      # === Renaming col headers =====
      
      sheet3 %>% 
        rename("Month" = "month") -> sheet3
      
      sheet4 %>% 
        rename("Hour" = "hour") -> sheet4
      
      sheet6 %>% 
        rename("Direction" = "direction") -> sheet6
      
      # ========== Rounding off ==========
      
      sheet1 %>%
        mutate(across(starts_with("ws"), ~ round(., 3))) %>%
        mutate(
          `Alpha` = round(`Alpha`, 4)
          # `Z0` = round(`Z0`, 4)
        ) -> sheet1
      
      sheet2 %>%
        mutate(
          `Alpha` = round(`Alpha`, 4)
          # `Z0` = round(`Z0`, 4)
        ) -> sheet2
      
      sheet3 %>%
        mutate(across(starts_with("ws"), ~ round(., 3))) %>%
        mutate(
          `Alpha` = round(`Alpha`, 4)
          # `Z0` = round(`Z0`, 4)
        ) -> sheet3
      
      sheet4 %>%
        mutate(across(starts_with("ws"), ~ round(., 3))) %>%
        mutate(
          `Alpha` = round(`Alpha`, 4)
          # `Z0` = round(`Z0`, 4)
        ) -> sheet4
      
      sheet5 %>%
        mutate(across(starts_with("ws"), ~ round(., 3))) %>%
        mutate(
          `Alpha` = round(`Alpha`, 4)
          # `Z0` = round(`Z0`, 4)
        ) -> sheet5
      
      sheet6 %>%
        mutate(across(starts_with("ws"), ~ round(., 3))) %>%
        mutate(
          `Alpha` = round(`Alpha`, 4)
          # `Z0` = round(`Z0`, 4)
        ) -> sheet6
      
      # ==== NEW CHANGES =====
      sheet2 %>%
        select(- `Sensor`) -> sheet2
      
      colnames(sheet3) <- gsub("^ws_(\\d+).*", "WS\\1", colnames(sheet3))
      
      sheet4 %>% 
        rename("Hr" = "Hour") -> sheet4
      colnames(sheet4) <- gsub("^ws_(\\d+).*", "WS\\1", colnames(sheet4)) 
      
      
      sheet6 %>% 
        rename("Direction Sector" = "Direction") -> sheet6
      colnames(sheet6) <- gsub("^ws_(\\d+).*", "WS\\1", colnames(sheet6))
      
      sheet1 %>% 
        rename("Timestamp" = "Date/Time") -> sheet1
      colnames(sheet1) <- gsub("^ws_(\\d+).*", "WS\\1", colnames(sheet1))
      
      sheet1[is.na(sheet1)] <- 9999
      
      
      datasets<-list(sheet2,sheet3,sheet4,sheet6,sheet5,sheet1)
      
      all_cols_counts <- 0
      total_cols <- 0
      
      for (i in seq_along(datasets)) {
        if (i == 5) {
          
          header_style <- createStyle(
            fontSize = 10,
            fontColour = "black",
            fgFill = colors[i %% length(colors) + 1],
            halign = "center",
            textDecoration = "bold",
            fontName = "Poppins"
          )
          
          total_cols <- 0
          
          table_colors <- c("#FFF2CC", "#DDEBF7", "#E2EFDA", "#FCD4FC", "#FCE4D6")
          n <- length(sensor_colname)
          f_colors <- table_colors[(1:n - 1) %% length(table_colors) + 1]
          
          for (se_name in 1:length(sensor_colname)) {
            
            month_hour_tab_style <- createStyle(
              fontSize = 10, 
              fontColour = "black", 
              fgFill = f_colors[se_name],
              halign = "center", 
              fontName = "Poppins"
            )
            
            header_style_1 <- createStyle(
              fontSize = 10, 
              fontColour = "black", 
              fgFill = f_colors[se_name],
              halign = "center", 
              textDecoration = "bold",
              fontName = "Poppins"
            )
            
            
            datasets[[i]] %>%
              select(month, hour, sensor_colname[se_name]) %>%
              pivot_wider(names_from = month, values_from = sensor_colname[se_name]) -> tempdf
            
            tempdf %>% 
              rename("Hour" = "hour") -> tempdf
            
            num_cols <- ncol(tempdf)
            num_rows <- nrow(tempdf)
            
            writeData(
              wb1, 
              sheet = new_sheet_name, 
              x = tempdf, 
              startRow = 5, 
              startCol = start_col, 
              colNames = TRUE
            )
            
            addStyle(
              wb1, 
              sheet = new_sheet_name, 
              style = month_hour_tab_style, 
              rows = 5:(num_rows + 5), 
              cols = start_col:(start_col + num_cols - 1), 
              gridExpand = TRUE
            )
            
            # Adding styles for col headers
            
            addStyle(
              wb1, 
              sheet = new_sheet_name, 
              style = header_style_1, 
              rows = 5, 
              cols = start_col:(start_col + num_cols - 1), 
              gridExpand = TRUE
            )
            
            # ========= Individual Merged Headers ============
            
            mergeCells(wb1, sheet = new_sheet_name, rows = 4, cols = start_col:(start_col + num_cols - 1))
            writeData(wb1, sheet = new_sheet_name, x = gsub("^ws_(\\d+).*", "WS\\1Mean", sensor_colname[se_name]), startRow = 4, startCol = start_col)
            addStyle(
              wb1, 
              sheet = new_sheet_name, 
              style = header_style_1, 
              rows = 4, 
              cols = start_col:(start_col + num_cols - 1), 
              gridExpand = TRUE
            )
            
            setColWidths(wb1, sheet = new_sheet_name, cols = start_col:(start_col + num_cols - 1), widths = 25)
            
            total_cols <- total_cols + num_cols + 2
            start_col <- start_col + num_cols + 2
          }
          
          start_col_df2 <- start_col - total_cols # Calculate starting column for df2
          mergeCells(wb1, sheet = new_sheet_name, rows = 3, cols = start_col_df2:(start_col - 3))
          writeData(wb1, sheet = new_sheet_name, x = tab_header_names[i], startRow = 3, startCol = start_col_df2)
          addStyle(
            wb1, 
            sheet = new_sheet_name, 
            style = header_style, 
            rows = 3, 
            cols = start_col_df2:(start_col - 3), 
            gridExpand = TRUE
          )
          
          start_col <- start_col - 2 + 4
          
        } 
        else {
          header_style <- createStyle(
            fontSize = 10, 
            fontColour = "black", 
            fgFill = colors[i %% length(colors) + 1],
            halign = "center", 
            textDecoration = "bold",
            fontName = "Poppins"
          )
          
          # Handle other datasets
          num_cols <- ncol(datasets[[i]])
          num_rows <- nrow(datasets[[i]])
          
          mergeCells(wb1, sheet = new_sheet_name, rows = 3, cols = start_col:(start_col+num_cols-1))
          writeData(wb1, sheet = new_sheet_name, x = tab_header_names[i], startRow = 3, startCol = start_col)
          addStyle(wb1, sheet = new_sheet_name, style = header_style, rows = 3, cols = start_col:(start_col+num_cols-1), gridExpand = TRUE)
          
          writeData(
            wb1,
            sheet = new_sheet_name,
            x = datasets[[i]],
            startRow = 4,
            startCol = start_col,
            colNames = TRUE
            # headerStyle = header_style
          )
          
          if (i == 6){
            addStyle(
              wb1,
              sheet = new_sheet_name,
              style = data_styles_ts[[i %% length(data_styles_ts) + 1]],
              rows = 4:(num_rows + 4),
              cols = start_col,
              gridExpand = TRUE
            )
            
            addStyle(
              wb1,
              sheet = new_sheet_name,
              style = data_styles[[i %% length(data_styles) + 1]],
              rows = 4:(num_rows + 4),
              cols = (start_col+1):(start_col + num_cols - 1),
              gridExpand = TRUE
            )
          } else {
            addStyle(
              wb1,
              sheet = new_sheet_name,
              style = data_styles[[i %% length(data_styles) + 1]],
              rows = 4:(num_rows + 4),
              cols = start_col:(start_col + num_cols - 1),
              gridExpand = TRUE
            )
          }
          
          # Adding styles for col header
          
          addStyle(
            wb1,
            sheet = new_sheet_name,
            style = header_style,
            rows = 4,
            cols = start_col:(start_col + num_cols - 1),
            gridExpand = TRUE
          )
          
          # setColWidths(wb1, sheet = new_sheet_name, cols = start_col:(start_col + num_cols - 1), widths = 35)
          
          if(i == 1 | i == 2 | i == 3 | i == 4){
            setColWidths(wb1, sheet = new_sheet_name, cols = start_col:(start_col + num_cols - 1), widths = 20)
          } else {
            setColWidths(wb1, sheet = new_sheet_name, cols = start_col:(start_col + num_cols - 1), widths = 35)
          }
          
          
          # Update column position with interval of 4 for other datasets
          start_col <- start_col + num_cols + 4
          all_cols_counts <- all_cols_counts + num_cols + 4
        }
      }
      
      all_cols_counts_f <- all_cols_counts + total_cols - 2
      
      # ======= Write the merged column header code ==========
      
      header_style_comb <- createStyle(
        fontSize = 22,
        fontColour = "black",
        fgFill = "#ffe699",
        halign = "left",
        valign = "center",
        textDecoration = "bold",
        fontName = "Poppins"
      )
      
      mergeCells(wb1, sheet = new_sheet_name, rows = 1, cols = 1:all_cols_counts_f)
      writeData(wb1, sheet = new_sheet_name, x = paste0("Combination",system_counts," - (",new_sheet_name,")"), startRow = 1, startCol = 1)
      addStyle(wb1, sheet = new_sheet_name, style = header_style_comb, rows = 1, cols = 1:all_cols_counts_f, gridExpand = TRUE)
      
      print("Created new template")
      saveWorkbook(wb1, file = paste0(session.token,"/Shear Analysis/03 Tables/","New_template.xlsx"),
                   overwrite = TRUE)
      
      print("The new template has been ended")
      print("Line #8324")
      
      system_counts <- system_counts + 1
    })
    
  }
  
  list("constant_report_table" = constant_report,
       "bymonth_report_table" = bymonth_report,
       "byhour_report_table" = byhour_report,
       "powerlawtable" = powerlawtable_report,
       "bymonthhourtable" = bymonth_hour_report) %>% saveRDS(paste0(session.token, "/Report_Tables.rds"))
  
  mean_momm_sensors_excel<- function(){
    
    ts_master_comb %>% 
      colnames()->ws_colnames
    
    
    filtered_columns <- ws_colnames[str_detect(ws_colnames, "^ws_\\d+")]
    
    
    data <- ts_master_comb  # Replace with your actual data frame
    
    # Initialize an empty named vector to store MOMM values
    momm_values <- vector("double", length(filtered_columns))
    names(momm_values) <- filtered_columns
    
    # Loop over the filtered column names and calculate MOMM
    for (sensor in filtered_columns) {
      momm_values[sensor] <- momm_calc(data, sensor)
    }
    
    column_means <- sapply(ts_master_comb[filtered_columns], mean, na.rm = TRUE)
    
    results_tibble <- tibble(
      sensor = names(column_means),
      mean = column_means,
      momm = momm_values
    )
    
    return (results_tibble)
  }
  
  
  
  
  
  #extrapolation plot ================
  
  wind_comparison_plot_report <- function(input.summary_ht){
    print("wind_comparison_plot")
    
    input.summary_ht -> xxx2 
    
    if(xxx2 == "NA"){
      ggplot() +
        theme(plot.caption = element_text(hjust=1,size=10,face="bold",color="red"))+
        theme(panel.background = element_rect(fill="white",color="black",size=1),
              panel.grid.major = element_line(color="#f1f1f1",size=0.3),
              panel.grid.minor = element_line(color="#f1f1f1",size=0.05))+
        annotate("text", x ='', y ='', label = "No Target Height Selected",size=13)+
        theme(axis.text = element_blank(),
              axis.ticks = element_blank(),
              axis.title = element_blank(),)-> plot_empty1
      plot_empty1
    }else{
      
      all_comb_extrapolation_comb  %>%
        filter(`Height [M]` == input.summary_ht) %>% 
        rename("Height[m]" = `Height [M]`,
               "MoMM" = `MoMM [m/s]`) -> allheights_means
      
      allheights_means %>% 
        create_wind_comparision_graph(xxx2,client_mast_name_rec,paste0("Wind Comparison Plot at ",xxx2,"m"))
      
    }
    
  }
  
  
  tryCatch({
    system_name <- client_mast_name_rec
    for (height in req(new_heights)){
      new_heights -> target_heights
      # for(j in 1:length(target_heights)){
      wind_comparison_location <- paste0(session.token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
      wind_comparison_plot_report(height)+
        theme(panel.background = element_rect(fill = "white",
                                              color = "white",
                                              size = 1),
              plot.background = element_rect(fill = "white",
                                             color = "white",
                                             size = 1),
              panel.grid.major = element_line(color = "#F1F1F1", size = 0.3),
              panel.grid.minor = element_line(color = "#F1F1F1", size = 0.05),
              plot.title = element_text(face = "bold", size = 33),
              plot.subtitle = element_text(face = "bold", size = 20),
              axis.title = element_text(face = "bold", size = 25),
              axis.text = element_text(face = "bold", size = 20),
              legend.text = element_text(face = "bold", size = 20),
              legend.title = element_text(face = "bold", size = 25),
              legend.position = "bottom" ,  legend.key.size = unit(1, "cm"),
              legend.key.width = unit(1, "cm"),
              legend.key.height = unit(0.8, "cm"),
              axis.ticks = element_blank()) ->wc_plot
      
      ggsave(wind_comparison_location,plot = wc_plot,
             width = 20,height = 10,units = "in",dpi = 100)
      add_logo(wind_comparison_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        image_write(wind_comparison_location)
      
      
    }
  },error = function(e){
    cat("ERROR :",conditionMessage(e), "\n")
    wind_comparison_location <- paste0(session.token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
    ggsave(wind_comparison_location, plot = no_data_plot(),
           width = 20,height = 10,units = "in",dpi = 100)
    
  })
  ## Define the worksheet for writing the data
  addWorksheet(wb1,'System Summary')
  print("It has started System Summary")
  
  title_style <- createStyle(
    fontSize = 22,
    fontColour = "black",
    fgFill = "#ffe699",
    halign = "left",
    valign = "center",
    textDecoration = "bold",
    fontName = "Poppins"
  )
  
  # Merge first three rows and add title
  mergeCells(wb1, sheet = "System Summary", rows = 1:3, cols = 1:40)
  writeData(wb1, sheet = "System Summary", x = "Shear Summary", startRow = 1, startCol = 1)
  addStyle(wb1, sheet = "System Summary", style = title_style, rows = 1:3, cols = 1:40, gridExpand = TRUE)
  
  paste(input.alpha, collapse = " ")->input_alpha
  paste(input.z0,collapse = " ")->input_z0
  
  system_summary_data_excel %>%
    add_row(`Project Details` = c("Alpha cutoff","Z0 cutoff"),
            `Client Details` = c(input_alpha,input_z0)
    ) ->system_summary_data_excel
  
  system_summary_data_excel <- system_summary_data_excel %>%
    mutate_all(~ gsub("\xb0", "°", .)) # Replace problematic characters
  
  # Re-encode all columns to UTF-8
  system_summary_data_excel <- system_summary_data_excel %>%
    mutate_all(~ stringi::stri_enc_toutf8(.))
  
  system_summary_data_excel %>%
    mutate("Client Details" = ifelse(
      `Project Details` %in% c("Alpha cutoff", "Z0 cutoff"),
      sub(" ", " to ", `Client Details`), `Client Details`
    )) -> system_summary_data_excel
  
  system_summary_data_excel %>% 
    bind_rows(tibble(`Project Details` = all_combinations_list, `Client Details` = "")) -> system_summary_data_excel
  
  system_summary_data_excel %>% 
    set_names(c("", ""))-> system_summary_data_excel
  
  
  # Define the style for the merged cell
  merged_style <- createStyle(
    fontSize = 14, 
    fontColour = "white", 
    fgFill = "darkblue", 
    halign = "center", 
    valign = "center"
  )
  
  
  header_style <- createStyle(fontSize = 10, fontColour = "#000000",
                              fgFill = "#D9E1F2", 
                              halign = "CENTER",
                              textDecoration = "Bold",
                              fontName = "Poppins")
  
  
  cell_style <- createStyle(fgFill = "#D9E1F2", halign = "CENTER",fontName = "Poppins",
                            fontSize = "10")
  
  cell_style_first_tab <- createStyle(
    fgFill = "#e2efda",
    halign = "CENTER",
    fontName = "Poppins",
    fontSize = "10"
  )
  
  cell_style_first_tab_headers <- createStyle(
    fgFill = "#e2efda",
    halign = "CENTER",
    fontName = "Poppins",
    fontSize = "10",
    textDecoration = "bold"
  )
  
  cell_style_first_tab_headers_1 <- createStyle(
    fgFill = "#D9E1F2",
    halign = "CENTER",
    fontName = "Poppins",
    fontSize = "10",
    textDecoration = "bold"
  )
  
  
  header_style_1 <- createStyle(fontSize = 10, fontColour = "#000000",
                                fgFill = "#DDEBF7", 
                                halign = "CENTER",
                                textDecoration = "Bold",
                                # border = "TopBottom",
                                fontName = "Poppins")
  
  
  cell_style_1 <- createStyle(fgFill = "#DDEBF7", halign = "CENTER",fontName = "Poppins",
                              fontSize = "10")
  
  cell_style_first_tab_headers_2 <- createStyle(
    fgFill = "#DDEBF7",
    halign = "CENTER",
    fontName = "Poppins",
    fontSize = "10",
    textDecoration = "bold"
  )
  
  
  # Headers - 1
  
  mergeCells(wb1, sheet = "System Summary", rows = 5, cols = 1:2)
  writeData(wb1, sheet = "System Summary", x = "Configuration", startRow = 5, startCol = 1)
  addStyle(wb1, sheet = "System Summary", style = cell_style_first_tab_headers, rows = 5, cols = 1:2, gridExpand = TRUE)
  
  writeData(wb1,sheet = "System Summary",system_summary_data_excel,1, startRow = 6,colNames = F)
  
  setColWidths(wb1, sheet ="System Summary", cols = 1:ncol(system_summary_data_excel), widths = 35)
  
  addStyle(wb1, sheet = "System Summary", style = cell_style_first_tab,
           rows = 6:(nrow(system_summary_data_excel)+5), cols = 1:(1+ ncol(system_summary_data_excel) - 1), gridExpand = TRUE)
  
  
  # ===== Summary =======
  
  mean_momm_sensors_excel() -> df_primary_momm
  
  df_primary_momm%>%
    mutate(height = as.numeric(str_extract(sensor, "\\d+"))) %>% 
    select(sensor, height, mean, momm) %>% 
    set_names(c("Sensor", "Height", "Mean[m/s]", "MoMM[m/s]")) -> df_primary_momm
  
  df_primary_momm %>%
    mutate(
      `Mean[m/s]` = round(`Mean[m/s]`, 3),
      `MoMM[m/s]` = round(`MoMM[m/s]`, 3)
    ) -> df_primary_momm
  
  df_primary_momm$Sensor <- gsub("^ws_(\\d+).*", "WS\\1", df_primary_momm$Sensor)
  df_primary_momm %>% 
    rename("Height [m]" = "Height") -> df_primary_momm
  
  # Headers - 2
  mergeCells(wb1, sheet = "System Summary", rows = 5, cols = 5:(5+ ncol(df_primary_momm)-1))
  writeData(wb1, sheet = "System Summary", x = "Summary", startRow = 5, startCol = 5)
  addStyle(wb1, sheet = "System Summary", style = cell_style_first_tab_headers_1, rows = 5, cols = 5:(5+ ncol(df_primary_momm)-1), gridExpand = TRUE)
  
  writeData(wb1,sheet = "System Summary",df_primary_momm,5, startRow = 6)
  setColWidths(wb1, sheet ="System Summary", cols = 5:(5 + ncol(df_primary_momm)-1), widths = (25))
  addStyle(wb1, sheet = "System Summary", style = header_style,
           rows = 6, cols = 5:(5 + ncol(df_primary_momm)-1), gridExpand = TRUE)
  
  addStyle(wb1, sheet = "System Summary", style = cell_style,
           rows = 7:(nrow(df_primary_momm) + 6), cols = 5:(5+ ncol(df_primary_momm)-1), gridExpand = TRUE)
  
  
  # ======= Selected combination and law =======
  all_comb_extrapolation_comb -> all_comb_extrapolation_comb_df
  
  all_comb_extrapolation_comb_df %>% 
    mutate(Law = str_to_title(Law)) -> all_comb_extrapolation_comb_df
  
  all_comb_extrapolation_comb_df %>% 
    mutate(
      'Included in Ensembling Approach?' = ifelse(Combination %in% combination_selected_new | Law %in% law_selected_new, FALSE, TRUE)
    ) %>% 
    select("Combination", "Law", "Method", "Included in Ensembling Approach?") -> all_comb_extrapolation_comb_df
  
  
  extrapolation_table_new %>%
    select("Combination", "Law", "Method", "status") %>%
    rename("Included in Ensembling Approach?" = "status") -> extrapolation_table_new
  
  cell_style_first_tab_headers_sel_comb <- createStyle(
    fgFill = "#FFF2CC",
    halign = "CENTER",
    fontName = "Poppins",
    fontSize = "10",
    textDecoration = "bold"
  )
  
  header_style_sel_comb <- createStyle(fontSize = 10, fontColour = "#000000",
                                       fgFill = "#FFF2CC", 
                                       halign = "CENTER",
                                       textDecoration = "Bold",
                                       # border = "TopBottom",
                                       fontName = "Poppins")
  
  
  cell_style_sel_comb <- createStyle(fgFill = "#FFF2CC", halign = "CENTER",fontName = "Poppins",
                                     fontSize = "10")
  
  merged_style_1 <- createStyle(
    fgFill = "#DDEBF7", halign = "CENTER",fontName = "Poppins",
    fontSize = "10", valign = "CENTER")
  
  
  # Headers - 3
  mergeCells(wb1, sheet = "System Summary", rows = 5, cols = 11:(11+ ncol(extrapolation_table_new)-1))
  writeData(wb1, sheet = "System Summary", x = "Selected Methods and Combinations", startRow = 5, startCol = 11)
  addStyle(wb1, sheet = "System Summary", style = cell_style_first_tab_headers_sel_comb, rows = 5, cols = 11:(11+ ncol(extrapolation_table_new)-1), gridExpand = TRUE)
  
  writeData(wb1,sheet = "System Summary",extrapolation_table_new,11, startRow = 6)
  
  addStyle(wb1, sheet = "System Summary", style = header_style_sel_comb,
           rows = 6, cols = 11:(11 + ncol(extrapolation_table_new)-1), gridExpand = TRUE)
  
  addStyle(wb1, sheet = "System Summary", style = cell_style_sel_comb,
           rows = 7:(nrow(extrapolation_table_new) + 6), cols = 11:(11+ ncol(extrapolation_table_new)-1), gridExpand = TRUE)
  
  colrange <- 11:(11 + ncol(extrapolation_table_new)-1)
  
  setColWidths(wb1, sheet ="System Summary", cols = colrange[1:(length(colrange) - 1)], widths = 30)
  setColWidths(wb1, sheet ="System Summary", cols = colrange[length(colrange)], widths = 40)
  
  
  
  start_col2<-17
  interval_2 <- 4
  
  all_comb_extrapolation_comb ->> all_comb_extrapolation_comb_ss
  
  
  for (i in all_combinations_list){
    all_comb_extrapolation_comb %>% 
      filter(Combination %in% i)->df1
    
    df1 %>% 
      select("Law", "Method", "Height [M]", "Windspeed [m/s]", "MoMM [m/s]") %>% 
      set_names(c("Law", "Method", "Target Height[m]", "Mean Wind Speed[m/s]", "MoMM[m/s]")) -> df1
    
    df1 %>%
      mutate(
        `Mean Wind Speed[m/s]` = round(`Mean Wind Speed[m/s]`, 3),
        `MoMM[m/s]` = round(`MoMM[m/s]`, 3)
      ) -> df1
    
    df1 %>% 
      mutate(Law = str_to_title(Law)) %>% 
      arrange(`Target Height[m]`) -> df1
    
    # Headers - 3
    mergeCells(wb1, sheet = "System Summary", rows = 5, cols = start_col2:(start_col2+ ncol(df_primary_momm)))
    writeData(wb1, sheet = "System Summary", x = i, startRow = 5, startCol = start_col2)
    addStyle(wb1, sheet = "System Summary", style = cell_style_first_tab_headers_2, rows = 5, cols = start_col2:(start_col2+ ncol(df_primary_momm)), gridExpand = TRUE)
    
    writeData(wb1,sheet = "System Summary",df1,start_col2, startRow = 6)
    # setColWidths(wb1, sheet ="System Summary", cols = start_col:(ncol(df1)+1), widths = (20))
    
    setColWidths(wb1, sheet ="System Summary", cols = start_col2:(start_col2 + ncol(df1)-1), widths = 30)
    
    addStyle(wb1, sheet = "System Summary", style = header_style_1,
             rows = 6, cols = start_col2:(start_col2 + ncol(df1) - 1), gridExpand = TRUE)
    
    addStyle(wb1, sheet = "System Summary", style = cell_style_1,
             rows = 7:(nrow(df1) + 6), cols = start_col2:(start_col2 + ncol(df1) - 1), gridExpand = TRUE)
    
    
    unique_heights <- unique(df1$`Target Height[m]`)
    
    for (height in unique_heights) {
      rows <- which(df1$`Target Height[m]` == height) + 1  # Adjust for header
      mergeCells(wb1, "System Summary", cols = start_col2+2, rows = range(rows+5))
      addStyle(wb1, sheet = "System Summary", style = merged_style_1, rows = range(rows+5), cols = start_col2+2, gridExpand = TRUE)
    }
    
    start_col2 <- start_col2 + ncol(df1) + interval_2
    
  }
  saveWorkbook(wb1, file = paste0(session.token,"/Shear Analysis/03 Tables/","New_template.xlsx"),
               overwrite = TRUE)
  
  print('It has ended the System summary')
  return(all_comb_extrapolation_comb)
}






get_extrapolation_data_ui <- function(input.select_height, input.drop_na_check, all_combinations_list,
                                      input.alpha, input.z0, session.token){
  
  print("========== get_extrapolation_data_ui ======================")
  source("wind_functions.R", local = T)
  
  all_comb_extrapolation_temp <- tibble()
  
  for (i_comb in 1:length(all_combinations_list)) {
    print(paste0("====================================================i_comb ==== ", all_combinations_list[i_comb]))
    # print("########## read parquet files ############################################## ") 
    {
      combination_ex <- all_combinations_list[i_comb]
      
      folder_path <- paste0(session.token, '/', combination_ex)
      if (!dir.exists(folder_path)) {
        
        if (input.drop_na_check) {
          folder_path <- paste0(session.token,'/without_na/', combination_ex)
        } else {
          folder_path <- paste0(session.token, '/with_na/', combination_ex)
        }
      }
      data_from_cron_all_comb <- read_parquet_files_in_folder(folder_path)
    }
    
    # common reactives across methods =================
    new_heights_fun <- function(){
      req(input.select_height) %>% as.numeric()
    }
    new_heights <- new_heights_fun()
    
    hts_for_computation_reactive_comb_fun <- function(){
      
      combination_ex %>% 
        # hts_for_computation_reactive() %>% 
        str_split(pattern = "_") %>% 
        unlist()
      
    }
    hts_for_computation_reactive_comb <- hts_for_computation_reactive_comb_fun()
    
    windsensor_input_comb_fun <- function(){
      ##print("windsensor_input")
      
      data_from_cron_all_comb$winddata_mean0 %>%
        colnames() %>%
        get_ws_for_all_ht() -> filesensors 
      # choices[1] -> comb_sel
      comb_sel <- combination_ex
      
      comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
      
      filesensors %>% 
        enframe() %>% 
        mutate(dig = value %>% parse_number() %>% round(4)) %>% 
        filter(dig %in% hts) %>% 
        mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
        filter(l3 == F) %>% 
        pull(value)
    }
    windsensor_input_comb <- windsensor_input_comb_fun()
    
    optimal_heights_rec_comb_fun <- function(){
      
      ##print("optimal_heights_rec_comb")
      tibble(input_heights = new_heights,
             nearest_sensor_heights = new_heights %>%
               map_dbl(get_nearest_height_val,
                       req(windsensor_input_comb) %>%
                         parse_number()),
             nearest_override_sensor_heights = new_heights %>%
               map_dbl(get_nearest_height_val,
                       req(hts_for_computation_reactive_comb) %>% as.numeric())) -> df 
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        dplyr::select(starts_with("ws")) %>% 
        colnames() %>% 
        get_ws_for_all_ht() %>% 
        enframe() %>% 
        rename(nearest_override_sensor_heights_colname = value) %>%
        mutate(nearest_sensor_heights = nearest_override_sensor_heights_colname %>% parse_number()) %>%
        group_by(nearest_sensor_heights) %>% 
        mutate(count = n()) %>% 
        mutate(l1 = (count == 1)) %>% 
        mutate(l2 =  nearest_override_sensor_heights_colname %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_syn_|_ne_|_sd_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")) %>% 
        filter(l1 == T | l2 == F) %>% 
        ungroup() %>% 
        mutate(l3 = nearest_override_sensor_heights_colname %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
        filter(l3 == F) %>% 
        filter(nearest_sensor_heights %in% df$nearest_sensor_heights) %>% 
        dplyr::select("nearest_sensor_heights","nearest_override_sensor_heights_colname") -> new_col_df
      
      left_join(df,new_col_df,by = "nearest_sensor_heights") ->ohr
    }
    optimal_heights_rec_comb <- optimal_heights_rec_comb_fun()
    
    max_height_sensor_name_optimal_table_rec_fun <- function(){
      print("max_height_sensor_name_optimal_table_rec")
      optimal_heights_rec_comb %>% 
        pull(nearest_override_sensor_heights) %>%
        max() -> max_height_optimal_table
      
      optimal_heights_rec_comb  %>%  
        filter(nearest_override_sensor_heights == max_height_optimal_table) %>% 
        slice(1) %>% 
        pull(nearest_override_sensor_heights_colname) 
    }
    max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_fun()
    
    ###### Constant tab #################################################
    
    
    # constant reactives =======================
    constant_alpha_z0_comb_fun <- function(){
      #print("constant_alpha_z0")
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      
      data_from_cron_all_comb$constant_alpha_from_cron %>% 
        mutate(
          constant_alpha_pl_capped = case_when(
            constant_alpha_pl < input.alpha[1] ~ input.alpha[1],
            constant_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ constant_alpha_pl
          ),
          constant_z0_ll_capped = case_when(
            constant_z0_ll < input.z0[1] ~ input.z0[1],
            constant_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ constant_z0_ll
          ),
          time_window_id = row_number()
        )
    }
    constant_alpha_z0_comb <- constant_alpha_z0_comb_fun()
    constant_alpha_z0_comb %>% 
      saveRDS(paste0(session.token,"/constant_alpha_z0_comb.RDS"))
    constant_winddata_mean_az_comb_fun <- function(){
      #print("constant_winddata_mean_az")
      data_from_cron_all_comb$winddata_mean_constant %>% 
        left_join(constant_alpha_z0_comb_fun(), 
                  by = "time_window_id")
    }
    constant_winddata_mean_az_comb <- constant_winddata_mean_az_comb_fun()
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb <- winddata_mean_download_tsv_2_comb_fun()
    
    constant_winddata_mean_az_comb_fun <- function(){
      #print("constant_winddata_mean_az")
      data_from_cron_all_comb$winddata_mean_constant %>% 
        left_join(constant_alpha_z0_comb_fun(), 
                  by = "time_window_id")
    }
    constant_winddata_mean_az_comb <- constant_winddata_mean_az_comb_fun()
    
    constant_predicted_power_law_comb_fun <- function(){
      #print('constant_predicted_power_law')
      new_heights %>% 
        map_dfc(predict_constant_ws, 
                data_from_cron_all_comb$winddata_mean0,
                constant_winddata_mean_az_comb_fun()$constant_alpha_pl, 
                optimal_heights_rec_comb) -> ts_constant_alpha 
      
      
      ts_constant_alpha %>% 
        summarise_all(mean, na.rm = T) %>% 
        mutate(time_window_id = row_number()) -> alpha
      
    }
    constant_predicted_power_law_comb<-constant_predicted_power_law_comb_fun()
    
    constant_predicted_log_law_comb_fun <- function(){
      #print("constant_predicted_log_law")
      
      new_heights %>% 
        map_dfc(predict_constant_ws_log_law, 
                data_from_cron_all_comb$winddata_mean0,
                constant_winddata_mean_az_comb_fun()$constant_z0_ll, 
                optimal_heights_rec_comb) -> ts_constant_z0
      
      
      ts_constant_z0 %>% 
        summarise_all(mean, na.rm = T) %>% 
        mutate(time_window_id = row_number())
    }
    constant_predicted_log_law_comb<-constant_predicted_log_law_comb_fun()
    
    constant_master_comb_fun <- function(){
      #print("constant_master")
      constant_winddata_mean_az_comb_fun() %>% 
        left_join(left_join(constant_predicted_power_law_comb_fun(),
                            constant_predicted_log_law_comb_fun()))
    }
    constant_master_comb<-constant_master_comb_fun()
    
    value_box_ws_comb_fun <- function(){
      #print("value_box_ws")
      constant_master_comb_fun() %>% 
        create_value_box_ws(new_heights)
    }
    value_box_ws_comb<-value_box_ws_comb_fun()
    
    const_momm_comb_fun <- function(){
      
      #print("const_momm reactive")
      
      # list(new_heights,
      #      optimal_heights_rec(),
      #      input$summary_ht,
      #      constant_winddata_mean_az(),
      #      winddata_mean_download_tsv_2_comb()) -> const_list_super
      
      constant_winddata_mean_az_comb_fun() %>%
        select(c(ts,constant_alpha_pl,time_window_id)) -> constantz
      
      winddata_mean_download_tsv_2_comb_fun() %>%
        select(-contains("WD")) %>%
        mutate(time_window_id= row_number())  -> timeseries_constant
      
      timeseries_constant %>%
        mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
        mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
      
      new_heights %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_constant_all,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "constant_alpha_pl") %>%
        mutate(time_window_id = row_number()) -> predicted_windspeed_constant
      
      timeseries_constant_all %>%
        left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
      
      # data_for_momm_constant %>%
      #   select(contains(paste0("ws_pl_",new_heights,"_m_s"))) %>%
      #   pull() %>%
      #   mean(na.rm = T) -> simple_mean_constant
      
      # data_for_momm_ts 
      
      
      vector_momm_pl<-c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_constant_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "constant_alpha_pl") %>%
          mutate(time_window_id = row_number()) -> predicted_windspeed_constant
        
        timeseries_constant_all %>%
          left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
        
        get_tab_alldata_power_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
        get_method_momm(tab_alldata) -> constant_momm 
        vector_momm_pl <- c(vector_momm_pl, constant_momm)
      }
      constant_momm_tibble_pl = tibble("Law" = "power",
                                       "Height [M]" = new_heights,
                                       "MoMM [m/s]" = vector_momm_pl)
      
      
      constant_winddata_mean_az_comb_fun() %>%
        select(c(ts,constant_z0_ll_capped,time_window_id)) -> constantz
      
      winddata_mean_download_tsv_2_comb_fun() %>%
        select(-contains("WD")) %>%
        mutate(time_window_id= row_number())  -> timeseries_constant
      
      timeseries_constant %>%
        mutate(constant_z0_ll_capped = constantz$constant_z0_ll_capped) %>%
        mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
      
      
      # data_for_momm_constant %>%
      #   select(contains(paste0("ws_ll_",req(new_heights) ,"_m_s"))) %>%
      #   pull() %>%
      #   mean(na.rm = T) -> simple_mean_constant
      
      #get_tab_alldata_log_law(data_for_momm_constant, new_heights) -> tab_alldata_constant
      # constant_momm_vector_ll = c()
      vector_momm_ll <- c()
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_constant_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "constant_z0_ll_capped") %>%
          mutate(time_window_id = row_number()) -> predicted_windspeed_constant
        timeseries_constant_all %>%
          left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
        get_tab_alldata_log_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
        get_method_momm(tab_alldata) -> constant_momm 
        vector_momm_ll <- c(vector_momm_ll, constant_momm)
      }
      
      constant_momm_tibble_ll = tibble("Law" = "log",
                                       "Height [M]" = new_heights,
                                       "MoMM [m/s]" = vector_momm_ll)
      
      rbind(constant_momm_tibble_pl, constant_momm_tibble_ll) ->const_tibble
      
      value_box_ws_comb_fun() -> df1 
      
      
      df1 %>% 
        rename(`Height [M]` = `Height [m]`)-> df1
      df1 %>% 
        left_join(const_tibble, by = c("Law","Height [M]"))->df1
      
      
    }
    const_momm_comb<-const_momm_comb_fun()
    
    # all reactives required for downlading plots and tables ->> numbers and stuff 
    # simulta saving plot in session 
    
    #variable used 
    # client_mast_name_rec
    
    ################################################## Timestamp reactives ################################
    
    ts_alpha_z0_comb_fun <- function(){
      #print("ts_alpha_z0")  
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      data_from_cron_all_comb$ts_alpha_z0_cron %>% 
        mutate(
          ts_alpha_pl_capped = case_when(
            ts_alpha_pl < input.alpha[1] ~ input.alpha[1],
            ts_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ ts_alpha_pl
          ),
          ts_z0_ll_capped = case_when(
            ts_z0_ll < input.z0[1] ~ input.z0[1],
            ts_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ ts_z0_ll
          ),
          ts_u_star = 0.4 * ts_slope_ll,
          time_window_id = row_number()
        ) -> ts_alpha_z0
      # End ts_alpha_z0 ----
      #print("time stamp ended =============== ")
      ts_alpha_z0
    }
    ts_alpha_z0_comb<-ts_alpha_z0_comb_fun()
    
    winddata_mean_ts_comb_fun <- function(){
      #print("winddata_mean_ts")
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      #print("winddata_mean end")
      wsmean
      
    }
    winddata_mean_ts_comb<-winddata_mean_ts_comb_fun()
    
    ts_winddata_mean_az_comb_fun <- function(){
      #print("ts_winddata_mean_az")
      
      winddata_mean_ts_comb %>% 
        left_join(ts_alpha_z0_comb, by = "date_time") %>% 
        mutate(ts = n() %>% as.numeric())
    }
    ts_winddata_mean_az_comb<-ts_winddata_mean_az_comb_fun()
    
    ts_predicted_power_law_comb_fun <- function(){
      #print("ts_predicted_power_law")
      new_heights %>% 
        map_dfc(predict_ts_ws,ts_winddata_mean_az_comb, optimal_heights_rec_comb) %>% 
        as_tibble() 
      
    }
    ts_predicted_power_law_comb<-ts_predicted_power_law_comb_fun()
    
    ts_predicted_log_law_comb_fun <- function(){
      
      #print("ts_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                ts_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "ts_z0_ll_capped")
    }
    ts_predicted_log_law_comb<-ts_predicted_log_law_comb_fun()
    
    ts_master_comb_fun <- function(){
      #print("ts_master")
      ts_winddata_mean_az_comb %>% 
        cbind(ts_predicted_power_law_comb,ts_predicted_log_law_comb ) %>% 
        mutate(time_window_id = row_number()) 
    }
    ts_master_comb<-ts_master_comb_fun()
    
    create_summary_ts(ts_master_comb) %>% 
      mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>% 
      mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts
    
    summary_ts$name %>% 
      map_dfc(momm_calculation, ts_master_comb) %>% 
      pivot_longer(tidyselect::everything()) %>% 
      rename(momm = value) -> mommts
    
    
    summary_ts %>% 
      left_join(mommts) %>% 
      mutate(`Height [M]` = name %>% parse_number()) %>% 
      dplyr::select(-name) %>% 
      rename(Law = rowname,
             `MoMM [m/s]` = momm,
             `Windspeed [m/s]` = mean_ws) %>% 
      dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_ts_table
    
    ##########################By month reactives ############################################
    bymonth_alpha_z0_comb_fun <- function(){
      #print("bymonth_alpha_z0_comb")
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      data_from_cron_all_comb$by_month_from_cron %>%
        mutate(
          bymonth_alpha_pl_capped = case_when(
            bymonth_alpha_pl < input.alpha[1] ~ input.alpha[1],
            bymonth_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ bymonth_alpha_pl
          ),
          bymonth_z0_ll_capped = case_when(
            bymonth_z0_ll < input.z0[1] ~ input.z0[1],
            bymonth_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ bymonth_z0_ll
          )
        ) -> df
      
      if(!"time_window_id" %in% names(df)) {
        df <- df %>%
          mutate(time_window_id = row_number())
      }
      
      df
    }
    bymonth_alpha_z0_comb<-bymonth_alpha_z0_comb_fun()
    
    winddata_mean_bymonth_comb_fun <- function(){
      #print("winddata_mean_bymonth_comb")
      data_from_cron_all_comb$winddata_mean %>% 
        select(-contains("WD")) %>% 
        mutate(month = date_time %>% 
                 lubridate::month(label = TRUE)) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(month) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), 
                                                          mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(time_window_id = row_number())
    }
    winddata_mean_bymonth_comb<-winddata_mean_bymonth_comb_fun()
    
    bymonth_winddata_mean_az_comb_fun <- function(){
      #print("bymonth_winddata_mean_az_comb")
      winddata_mean_bymonth_comb %>% 
        left_join(bymonth_alpha_z0_comb, 
                  by = "time_window_id")
    }
    bymonth_winddata_mean_az_comb<-bymonth_winddata_mean_az_comb_fun()
    
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
    
    bymonth_predicted_power_law_comb_fun <- function(){
      #print("bymonth_predicted_power_law")
      
      new_heights %>% 
        map_dfc(add_col_to_df, 
                bymonth_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bymonth_alpha_pl") %>% 
        mutate(time_window_id = row_number())
    }
    bymonth_predicted_power_law_comb<-bymonth_predicted_power_law_comb_fun()
    
    bymonth_predicted_log_law_comb_fun <- function (){
      
      #print("bymonth_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                bymonth_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bymonth_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    bymonth_predicted_log_law_comb<-bymonth_predicted_log_law_comb_fun()
    
    
    
    bymonth_master_comb_fun  <- function(){
      #print("bymonth_master")
      bymonth_winddata_mean_az_comb %>% 
        left_join(left_join(bymonth_predicted_power_law_comb,
                            bymonth_predicted_log_law_comb)) 
      
    }
    bymonth_master_comb<-bymonth_master_comb_fun()
    
    bymonth_momm_comb_fun <-  function(){
      
      
      # list(bymonth_winddata_mean_az(),
      #      winddata_mean_download_tsv_2(),
      #      new_heights,
      #      optimal_heights_rec_comb)->mylist_super
      
      bymonth_winddata_mean_az_comb  %>%
        select(c(ts,month,bymonth_alpha_pl))->monthz
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) %>%
        mutate(time_window_id= row_number())  -> timeseries_bymonth
      
      timeseries_bymonth %>%
        left_join(monthz, by="month") ->timeseries_bymonth_all
      
      
      
      
      
      #get_tab_alldata_power_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
      vector_momm_pl = c()
      vector_mean_pl = c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_bymonth_all,
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb) %>%
                    parse_number(),
                  "bymonth_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bymonth1
        
        timeseries_bymonth_all %>%
          left_join(predicted_windspeed_bymonth1, by="time_window_id") -> data_for_momm_bymonth
        
        data_for_momm_bymonth %>%
          select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T)->simple_mean_bymonth
        vector_mean_pl <- c(vector_mean_pl, simple_mean_bymonth)
        
        get_tab_alldata_power_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
        get_method_momm(tab_alldata_bymonth) -> bymonth_momm 
        vector_momm_pl <- c(vector_momm_pl, bymonth_momm)
      }
      
      
      
      
      bymonth_momm_vector_pl = tibble("Law" = "power",
                                      "Height [M]" = new_heights,
                                      "Windspeed [m/s]" = vector_mean_pl,
                                      "MoMM [m/s]" = vector_momm_pl)
      #get_method_momm(tab_alldata_bymonth) -> bymonth_momm
      
      
      
      bymonth_winddata_mean_az_comb  %>%
        select(c(ts,month,bymonth_z0_ll_capped))->monthz
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) %>%
        mutate(time_window_id= row_number())  -> timeseries_bymonth
      
      timeseries_bymonth %>%
        left_join(monthz, by="month") ->timeseries_bymonth_all
      
      
      
      
      #get_tab_alldata_log_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
      vector_momm_ll = c()
      vector_mean_ll = c()
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_bymonth_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "bymonth_z0_ll_capped") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bymonth
        
        timeseries_bymonth_all %>%
          left_join(predicted_windspeed_bymonth, by="time_window_id") -> data_for_momm_bymonth
        
        data_for_momm_bymonth %>%
          select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T)->simple_mean_bymonth
        vector_mean_ll <- c(vector_mean_ll, simple_mean_bymonth)
        
        get_tab_alldata_log_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
        get_method_momm(tab_alldata_bymonth) -> bymonth_momm 
        vector_momm_ll <- c(vector_momm_ll, bymonth_momm)
      }
      
      
      
      
      bymonth_momm_vector_ll = tibble("Law" = "log",
                                      "Height [M]" = new_heights,
                                      "Windspeed [m/s]" = vector_mean_ll,
                                      "MoMM [m/s]" = vector_momm_ll)
      
      rbind(bymonth_momm_vector_pl, bymonth_momm_vector_ll) -> bymonth_momm_tibble
      
      
      
    }
    bymonth_momm_comb<-bymonth_momm_comb_fun()
    
    ##################################### By Direction reactives ############################
    
    bydirection_alpha_z0_comb_fun <-function(){
      #print("bydirection_alpha_z0_comb")
      # input.alpha <- req(input$alpha) %>% as.numeric()
      # input.z0 <- req(input$z0) %>% as.numeric()
      data_from_cron_all_comb$by_direction_method_from_cron %>% 
        mutate(
          bydirection_alpha_pl_capped = case_when(
            bydirection_alpha_pl < input.alpha[1] ~ input.alpha[1],
            bydirection_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ bydirection_alpha_pl
          ),
          bydirection_z0_ll_capped = case_when(
            bydirection_z0_ll < input.z0[1] ~ input.z0[1],
            bydirection_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ bydirection_z0_ll
          ),
          direction_id = row_number()
        )
    }
    bydirection_alpha_z0_comb<-bydirection_alpha_z0_comb_fun()
    
    winddata_mean_bydirection_comb_fun <- function(){
      #print("winddata_mean_bydirection_comb")
      c("N","NNE","NE","ENE","E","ESE",
        "SE","SSE","S","SSW","SW","WSW",
        "W","WNW","NW","NNW") -> direction_levels
      data_from_cron_all_comb$winddata_mean %>% 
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
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) %>% 
        group_by(direction) %>%
        mutate(direction = factor(direction, levels = direction_levels))%>% 
        arrange(direction) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), 
                                                          mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(direction_id = row_number())
    }
    winddata_mean_bydirection_comb<-winddata_mean_bydirection_comb_fun()
    
    bydirection_winddata_mean_az_comb_fun <- function(){
      #print("bydirection_winddata_mean_az_comb")
      winddata_mean_bydirection_comb %>% 
        left_join(bydirection_alpha_z0_comb, 
                  by = "direction_id")
    }
    bydirection_winddata_mean_az_comb<-bydirection_winddata_mean_az_comb_fun()
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
    
    
    bydirection_predicted_power_law_comb_fun <- function(){
      #print("bydirection_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                bydirection_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_alpha_pl") %>% 
        mutate(direction_id = row_number())
    }
    bydirection_predicted_power_law_comb <-bydirection_predicted_power_law_comb_fun()
    
    bydirection_predicted_log_law_comb_fun <- function(){
      #print("bydirection_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                bydirection_winddata_mean_az_comb_fun(),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "bydirection_z0_ll") %>% 
        mutate(direction_id = row_number())
    }
    bydirection_predicted_log_law_comb<-bydirection_predicted_log_law_comb_fun()
    
    bydirection_master_fun <- function(){
      #print("bydirection_master")
      bydirection_winddata_mean_az_comb %>% 
        left_join(left_join(bydirection_predicted_power_law_comb,
                            bydirection_predicted_log_law_comb))
    }
    bydirection_master<-bydirection_master_fun()
    
    bydirection_momm_comb_fun <- function(){
      bydirection_winddata_mean_az_comb %>%
        select(c(ts,direction,bydirection_alpha_pl)) -> directionz
      winddata_mean_download_tsv_2_comb %>%
        dplyr::select(-time_window_id) %>%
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
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection
      
      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all
      vector_mean_pl <- c()
      vector_momm_pl <- c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_bydirection_all,
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb) %>%
                    parse_number(),
                  "bydirection_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bydirection1
        timeseries_bydirection_all %>%
          left_join(predicted_windspeed_bydirection1, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_bydirection
        data_for_momm_bydirection %>%
          select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_bydirection
        vector_mean_pl <- c(vector_mean_pl, simple_mean_bydirection)
        
        get_tab_alldata_power_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
        get_method_momm(tab_alldata_bydirection) -> bydirection_momm_pl
        vector_momm_pl <- c(vector_momm_pl, bydirection_momm_pl)
      }
      
      
      
      bydirection_momm_vector_pl = tibble("Law" = "power",
                                          "Height [M]" = new_heights,
                                          "Windspeed [m/s]" = vector_mean_pl,
                                          "MoMM [m/s]" = vector_momm_pl)
      
      bydirection_winddata_mean_az_comb %>%
        select(c(ts,direction,bydirection_z0_ll)) -> directionz
      
      winddata_mean_download_tsv_2_comb %>%
        dplyr::select(-time_window_id) %>%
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
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection
      
      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all
      
      
      
      vector_mean_ll <- c()
      vector_momm_ll <- c()
      new_heights->target_heights
      
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>% 
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_bydirection_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "bydirection_z0_ll") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_bydirection
        
        #print("Direction done...")
        timeseries_bydirection_all %>%
          left_join(predicted_windspeed_bydirection, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_bydirection
        
        data_for_momm_bydirection %>%
          select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_bydirection
        
        vector_mean_ll <- c(vector_mean_ll, simple_mean_bydirection)
        
        get_tab_alldata_log_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
        get_method_momm(tab_alldata_bydirection) -> bydirection_momm_ll
        
        vector_momm_ll <- c(vector_momm_ll, bydirection_momm_ll)
      }
      
      bydirection_momm_vector_ll = tibble("Law" = "log",
                                          "Height [M]" = new_heights,
                                          "Windspeed [m/s]" = vector_mean_ll,
                                          "MoMM [m/s]" = vector_momm_ll)
      
      rbind(bydirection_momm_vector_pl, bydirection_momm_vector_ll) -> bydirection_tibble
      
    }
    bydirection_momm_comb<-bydirection_momm_comb_fun()
    
    #####################plot 5 by direction reactives ###############################
    wdcheck_fun <- function(){
      print("wdcheck")
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      
      wscols %>% 
        enframe() %>% 
        mutate(wdcatch = value %>% str_detect("wd")) %>% 
        filter(wdcatch == T) 
    }
    wdcheck<-wdcheck_fun()
    
    
    #################################### By Hour Reactives ###################################
    
    byhour_alpha_z0_comb_fun <- function(){
      #print("byhour_alpha_z0_comb")
      
      # input$alpha %>% as.numeric() -> input.alpha
      # input$z0 %>% as.numeric() -> input.z0
      
      data_from_cron_all_comb$by_hour_cron_data %>% 
        mutate(
          byhour_alpha_pl_capped = case_when(
            byhour_alpha_pl < input.alpha[1] ~ input.alpha[1],
            byhour_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ byhour_alpha_pl
          ),
          byhour_z0_ll_capped = case_when(
            byhour_z0_ll < input.z0[1] ~ input.z0[1],
            byhour_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ byhour_z0_ll
          ),
          time_window_id = row_number()
        ) 
    }
    byhour_alpha_z0_comb<-byhour_alpha_z0_comb_fun()
    
    winddata_mean_byhour_comb_fun <- function(){
      #print("winddata_mean_byhour_comb")
      data_from_cron_all_comb$winddata_mean %>% 
        select(-contains("WD")) %>% 
        mutate(hour = date_time %>% hour()) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(req(windsensor_input_comb)), mean, na.rm = TRUE), .groups = 'drop') %>% 
        mutate(time_window_id = row_number()) 
      
    }
    winddata_mean_byhour_comb<-winddata_mean_byhour_comb_fun()
    
    byhour_winddata_mean_az_comb_fun <- function(){
      #print("byhour_winddata_mean_az_comb")
      winddata_mean_byhour_comb %>% 
        left_join(byhour_alpha_z0_comb, 
                  by = "time_window_id") 
    }
    byhour_winddata_mean_az_comb<-byhour_winddata_mean_az_comb_fun()
    
    winddata_mean_download_tsv_2_comb_fun <- function(){
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        colnames() -> wscols
      windsensor_input_comb -> windsensor_input_comb_super
      wscols %>% 
        enframe() %>% 
        filter(value %in% windsensor_input_comb) -> check_data
      if(nrow(check_data) == length(windsensor_input_comb)){
        
        data_from_cron_all_comb$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input_comb),contains("wd"))) %>%
          arrange(date_time) %>%
          mutate(time_window_id = row_number()) %>%
          rename("WD" = all_of(starts_with("wd"))) -> wsmean
      } else {
        tibble() -> wsmean
      }
      wsmean
      
    }
    winddata_mean_download_tsv_2_comb<-winddata_mean_download_tsv_2_comb_fun()
    
    byhour_predicted_power_law_comb_fun <- function(){
      #print("byhour_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_alpha_pl") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_power_law_comb<-byhour_predicted_power_law_comb_fun()
    
    byhour_predicted_log_law_comb_fun <- function(){
      #print("byhour_predicted_log_law")
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                byhour_winddata_mean_az_comb,
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "byhour_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    byhour_predicted_log_law_comb<-byhour_predicted_log_law_comb_fun()
    
    byhour_master_fun <- function(){
      #print("byhour_master")
      byhour_winddata_mean_az_comb %>% 
        left_join(left_join(byhour_predicted_power_law_comb,
                            byhour_predicted_log_law_comb)) 
    }
    byhour_master<-byhour_master_fun()
    
    byhour_momm_comb_fun <-  function(){
      
      byhour_winddata_mean_az_comb %>%
        select(c(ts,hour,byhour_alpha_pl,byhour_z0_ll_capped))->hourz
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(hour = date_time %>% hour()) -> timeseries_byhour
      
      timeseries_byhour %>%
        left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all
      
      
      vector_mean_pl = c()
      vector_momm_pl = c()
      #get_tab_alldata_power_law(data_for_momm_byhour, req(new_heights)) -> tab_alldata_byhour
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_byhour_all,
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% as.numeric() %>%
                    lookup_sensor_colname(optimal_heights_rec_comb) %>%
                    parse_number(),
                  "byhour_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_byhour1
        
        timeseries_byhour_all %>%
          left_join(predicted_windspeed_byhour1, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_byhour
        
        data_for_momm_byhour %>%
          select(contains(paste0("ws_pl_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_byhour
        vector_mean_pl <- c(vector_mean_pl, simple_mean_byhour)
        
        get_tab_alldata_power_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
        get_method_momm(tab_alldata_byhour) -> byhour_momm 
        vector_momm_pl <- c(vector_momm_pl, byhour_momm)
      }
      
      
      byhour_momm_vector_pl = tibble("Law" = "power",
                                     "Height [M]" = new_heights,
                                     "Windspeed [m/s]" = vector_mean_pl,
                                     "MoMM [m/s]" = vector_momm_pl)
      
      
      winddata_mean_download_tsv_2_comb %>%
        select(-contains("WD")) %>%
        mutate(hour = date_time %>% hour()) -> timeseries_byhour
      
      timeseries_byhour %>%
        left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all
      
      
      
      
      
      vector_mean_ll = c()
      vector_momm_ll = c()
      new_heights->target_heights
      for(i in 1:length(target_heights)){
        
        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_byhour_all,
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb),
                  target_heights[i] %>% 
                    lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                    parse_number(),
                  "byhour_z0_ll_capped") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_byhour
        
        timeseries_byhour_all %>%
          left_join(predicted_windspeed_byhour, by="time_window_id") %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) -> data_for_momm_byhour
        
        data_for_momm_byhour %>%
          select(contains(paste0("ws_ll_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_byhour
        vector_mean_ll <- c(vector_mean_ll, simple_mean_byhour)
        
        get_tab_alldata_log_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
        get_method_momm(tab_alldata_byhour) -> byhour_momm 
        vector_momm_ll <- c(vector_momm_ll, byhour_momm)
      }
      
      
      
      byhour_momm_vector_ll = tibble("Law" = "log",
                                     "Height [M]" = new_heights,
                                     "Windspeed [m/s]" = vector_mean_ll,
                                     "MoMM [m/s]" = vector_momm_ll)
      
      
      # req(byhour_master()) -> byhour_master
      # byhour_master %>% 
      #   create_value_box_ws(input.select_height ) -> df1
      
      rbind(byhour_momm_vector_pl, byhour_momm_vector_ll) -> byhour_momm_tibble
      
      
    }
    byhour_momm_comb<-byhour_momm_comb_fun()
    
    
    ################################ BY Month Hour Reactives #################################
    windsensor_filter_input_comb_fun <- function(){
      
      #print("windsensor_filter_input")
      data_from_cron_all_comb$winddata_mean0 %>%
        colnames() %>%
        get_ws_for_all_ht() -> filesensors
      comb_sel <- combination_ex
      comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
      
      filesensors %>% 
        enframe() %>% 
        mutate(dig = value %>% parse_number() %>% round(4)) %>% 
        filter(dig %in% hts) %>% 
        mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>% 
        filter(l3 == F) %>% 
        pull(value)
    }
    windsensor_filter_input_comb <- windsensor_filter_input_comb_fun()
    
    winddata_mean_by_month_hour_comb_fun <- function(){
      #print("winddata_mean_by_month_hour")
      data_from_cron_all_comb$winddata_mean %>% 
        mutate(hour = date_time %>% hour()) %>% 
        mutate(month = date_time %>% 
                 lubridate::month(label=TRUE)) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(month,hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
        ungroup() %>% 
        mutate(time_window_id = row_number())
    }
    winddata_mean_by_month_hour_comb<-winddata_mean_by_month_hour_comb_fun()
    
    ws_by_month_hour_comb_fun <- function(){
      #print("ws_by_month_hour")
      input.windspeed_threshold <- 0
      winddata_mean_by_month_hour_comb %>% 
        mutate(across(c(windsensor_filter_input_comb), custom_replace_na_function, input.windspeed_threshold)) %>% 
        drop_na() %>%
        pivot_longer(-c(ts,hour,month,time_window_id), 
                     names_to = "sensor", 
                     values_to = "ws") %>% 
        separate(sensor, 
                 into = c("c1","ht","stat","m","s"), 
                 sep = "_", 
                 convert = TRUE) %>%
        dplyr::select(-c(c1,stat,m,s)) %>%
        filter(ws > 0) %>%
        mutate(x = log(ht),
               yp = log(ws))
    }
    ws_by_month_hour_comb<-ws_by_month_hour_comb_fun()
    
    by_month_hour_models_pl_comb_fun <- function(){
      #print("by_month_hour_models_pl_comb")
      ws_by_month_hour_comb %>% 
        plyr::dlply("time_window_id", function(df) lm(yp ~ x, data = df, na.action=na.omit))
    }
    by_month_hour_models_pl_comb<-by_month_hour_models_pl_comb_fun()
    
    by_month_hour_models_ll_comb_fun <- function(){
      #print("by_month_hour_models_ll_comb")
      ws_by_month_hour_comb %>% 
        plyr::dlply("time_window_id", 
                    function(df) lm(ws ~ x, data = df, na.action=na.omit))
    }
    by_month_hour_models_ll_comb<-by_month_hour_models_ll_comb_fun()
    
    by_month_hour_alpha_pl_comb_fun <- function(){
      #print("by_month_hour_alpha_pl_comb")
      plyr::ldply(by_month_hour_models_pl_comb, coef) %>% 
        select(time_window_id, x)
      #pull(x)
    }
    by_month_hour_alpha_pl_comb<-by_month_hour_alpha_pl_comb_fun()
    
    
    by_month_hour_slope_ll_comb_fun <- function(){
      #print("by_month_hour_slope_ll_comb")
      plyr::ldply(by_month_hour_models_ll_comb, coef) %>% pull(x) 
      
    }
    by_month_hour_slope_ll_comb<-by_month_hour_slope_ll_comb_fun()
    
    by_month_hour_intercept_ll_comb_fun <- function(){
      #print("by_month_hour_intercept_ll_comb")
      plyr::ldply(by_month_hour_models_ll_comb, coef) %>% pull("(Intercept)") 
      
    }
    by_month_hour_intercept_ll_comb<-by_month_hour_intercept_ll_comb_fun()
    
    by_month_hour_z0_ll_comb_fun <- function(){
      #print("by_month_hour_z0_ll_comb")
      exp(-(by_month_hour_intercept_ll_comb/by_month_hour_slope_ll_comb))
    }
    by_month_hour_z0_ll_comb<-by_month_hour_z0_ll_comb_fun()
    
    
    by_month_hour_alpha_z0_comb_fun <- function(){
      #print("by_month_hour_alpha_z0_comb")
      # input$alpha %>% as.numeric() -> input.alpha
      # input$z0 %>% as.numeric() -> input.z0
      
      tibble(by_month_hour_alpha_pl = by_month_hour_alpha_pl_comb$x,
             by_month_hour_z0_ll = by_month_hour_z0_ll_comb,
             by_month_hour_slope_ll = by_month_hour_slope_ll_comb) %>% 
        mutate(
          by_month_hour_alpha_pl_capped = case_when(
            by_month_hour_alpha_pl < input.alpha[1] ~ input.alpha[1],
            by_month_hour_alpha_pl > input.alpha[2] ~ input.alpha[2],
            TRUE ~ by_month_hour_alpha_pl
          ),
          by_month_hour_z0_ll_capped = case_when(
            by_month_hour_z0_ll < input.z0[1] ~ input.z0[1],
            by_month_hour_z0_ll > input.z0[2] ~ input.z0[2],
            TRUE ~ by_month_hour_z0_ll
          ),
          time_window_id = by_month_hour_alpha_pl_comb$time_window_id
        ) 
    }
    by_month_hour_alpha_z0<-by_month_hour_alpha_z0_comb_fun()
    
    winddata_mean_by_month_hour_comb_fun <- function(){
      #print("winddata_mean_by_month_hour")
      data_from_cron_all_comb$winddata_mean %>% 
        mutate(hour = date_time %>% hour()) %>% 
        mutate(month = date_time %>% 
                 lubridate::month(label=TRUE)) %>% 
        dplyr::select(-c(date_time,time_window_id)) %>% 
        group_by(month,hour) %>% 
        summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input_comb), mean, na.rm = TRUE), .groups = 'drop') %>% 
        ungroup() %>% 
        mutate(time_window_id = row_number())
    }
    winddata_mean_by_month_hour_comb<-winddata_mean_by_month_hour_comb_fun()
    
    by_month_hour_winddata_mean_az_comb_fun <- function(){
      #print("by_month_hour_winddata_mean_az_comb")
      winddata_mean_by_month_hour_comb %>% 
        left_join(by_month_hour_alpha_z0, 
                  by = "time_window_id")
    }
    by_month_hour_winddata_mean_az_comb<-by_month_hour_winddata_mean_az_comb_fun()
    
    bymonth_hour_ts_predicted_power_law_for_extrapolation_fun <- function(){
      #print("bymonth_hour_ts_predicted_power_law")
      new_heights %>% 
        map_dfc(predict_monthhour_ws, data_from_cron_all_comb$winddata_mean0,  by_month_hour_winddata_mean_az_comb %>% 
                  dplyr::select(month, hour, by_month_hour_alpha_pl_capped), optimal_heights_rec_comb) -> mhdf
      
      data_from_cron_all_comb$winddata_mean0 %>% 
        bind_cols(mhdf)
      
    }
    bymonth_hour_ts_predicted_power_law_for_extrapolation<-bymonth_hour_ts_predicted_power_law_for_extrapolation_fun()
    
    create_summary_ts(bymonth_hour_ts_predicted_power_law_for_extrapolation %>%
                        rename(ts = date_time)) %>% 
      mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) -> summary_monthhour
    
    summary_monthhour$name %>% 
      map_dfc(momm_calculation, bymonth_hour_ts_predicted_power_law_for_extrapolation) %>% 
      pivot_longer(tidyselect::everything()) %>% 
      rename(momm = value) -> mommmonth_hour
    
    summary_monthhour %>% 
      left_join(mommmonth_hour) %>% 
      mutate(Method = "Month Hour") %>% 
      mutate(`Height [M]` = name %>% parse_number()) %>% 
      dplyr::select(-name) %>% 
      rename(Law = rowname,
             `MoMM [m/s]` = momm,
             `Windspeed [m/s]` = mean_ws) %>% 
      dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_monthhour_table
    
    by_month_hour_predicted_power_law_fun <- function(){
      print("by_month_hour_predicted_power_law")
      new_heights %>% 
        map_dfc(add_col_to_df, 
                by_month_hour_winddata_mean_az_comb, 
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "by_month_hour_alpha_pl") %>% 
        mutate(time_window_id = row_number()) 
    }
    by_month_hour_predicted_power_law <- by_month_hour_predicted_power_law_fun()
    
    by_month_hour_predicted_log_law_fun <- function(){
      print("by_month_hour_predicted_log_law")
      
      new_heights %>% 
        map_dfc(add_col_to_df_log_law, 
                by_month_hour_winddata_mean_az_comb %>% ungroup(),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb),
                new_heights %>% 
                  lookup_sensor_colname(optimal_heights_rec_comb) %>% 
                  parse_number(),
                "by_month_hour_z0_ll") %>% 
        mutate(time_window_id = row_number())
    }
    by_month_hour_predicted_log_law <- by_month_hour_predicted_log_law_fun()
    
    by_month_hour_master_fun <- function(){
      print("by_month_hour_master")
      by_month_hour_winddata_mean_az_comb %>% 
        left_join(left_join(by_month_hour_predicted_power_law,
                            by_month_hour_predicted_log_law)) -> extract 
      
      extract %>%
        select(all_of(starts_with(windsensor_filter_input_comb))) %>% max(na.rm = T) %>% floor()-> max_limit_windspeed_thres
      max_val_slider <- max_limit_windspeed_thres
      
      return(extract)
    }
    by_month_hour_master <- by_month_hour_master_fun()
    
    ############################### Merging the Data into Single Dataframe ########################################################################
    
    
    const_momm_comb %>% 
      mutate(Method = "Constant") -> final_constant_table
    
    bymonth_momm_comb %>%
      mutate(Method = "Month") -> final_month_table
    
    bydirection_momm_comb %>%
      mutate(Method = "Direction") %>%
      filter(Law == "power") -> final_direction_table
    
    byhour_momm_comb %>%
      mutate(Method = "Hour") -> final_hour_table
    
    bind_rows(final_ts_table,
              final_constant_table,
              final_month_table,
              final_hour_table,
              final_monthhour_table,
              final_direction_table) -> new_master_tab
    
    new_master_tab %>% 
      mutate(Combination = all_combinations_list[i_comb])  -> comb_tibble
    bind_rows(all_comb_extrapolation_temp, comb_tibble) -> all_comb_extrapolation_temp
    
    all_comb_extrapolation_temp -> all_comb_extrapolation_comb
    
  }
  return(all_comb_extrapolation_comb)
}