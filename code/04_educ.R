setwd('/Users/raphaelvochtel/Documents/inflation_exp')
my_dir                 <- getwd()
input_data_path        <- paste0(my_dir,'/input_data')

load( file = paste0(input_data_path, "/ready_to_use_data.RData") )

path_result_table = file.path(base_output_path, paste0("results_educ.tex"))

educs = c(1, 2, 3)
split_labels = c("lower secundary", "higher secondary", "higher education")

