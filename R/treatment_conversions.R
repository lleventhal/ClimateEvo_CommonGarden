
#' Title
#'
#' @return
#' @export
#'
#' @examples
#'
zone_to_treatment_conversion <- function(df, zone_column_name) {
  # Ensure that the zone column exists in the data frame
  if (!(zone_column_name %in% colnames(df))) {
    stop(paste("Column", zone_column_name, "not found in the data frame."))
  }

  # Create a new column 'treatment' based on the mapping
  df$treatment <- ifelse(df[[zone_column_name]] %in% c(5, 25), '-50% CA',
                         ifelse(df[[zone_column_name]] %in% c(11, 26), 'Natural CA',
                                ifelse(df[[zone_column_name]] %in% c(1, 21), 'Daily min',
                                       ifelse(df[[zone_column_name]] %in% c(2, 22), 'Daily max',
                                              ifelse(df[[zone_column_name]] %in% c(3, 16), 'Daily med',
                                                     ifelse(df[[zone_column_name]] %in% c(6, 17), 'Weekly min',
                                                            ifelse(df[[zone_column_name]] %in% c(7, 15), 'Weekly max',
                                                                   ifelse(df[[zone_column_name]] %in% c(9, 18), 'Weekly med',
                                                                          ifelse(df[[zone_column_name]] %in% c(10, 19), 'Monthly max',
                                                                                 ifelse(df[[zone_column_name]] %in% c(12, 23), 'Monthly med',
                                                                                        ifelse(df[[zone_column_name]] %in% c(13, 14), 'Biweekly med',
                                                                                               ifelse(df[[zone_column_name]] %in% c(4, 24), 'Biweekly max',
                                                                                                      ifelse(df[[zone_column_name]] == 20, 'Monthly min',
                                                                                                             ifelse(df[[zone_column_name]] %in% c(8, 27), 'Biweekly min', 'error'
                                                                                                             ))))))))))))))

  return(df)
}

drought_level_conversion<-function(l){
  ifelse(all$zone ==5 | all$zone == 25,14,
         ifelse(all$zone == 11 | all$zone == 26,13,
                ifelse(all$zone == 1 | all$zone == 21,3,
                       ifelse(all$zone == 2 | all$zone == 22,1,
                              ifelse(all$zone == 3 | all$zone == 16,2,
                                     ifelse(all$zone == 6 | all$zone == 17,6,
                                            ifelse(all$zone == 7 | all$zone == 15,4,
                                                   ifelse(all$zone == 9 | all$zone == 18,5,
                                                          ifelse(all$zone == 10 | all$zone == 19,10,
                                                                 ifelse(all$zone == 12 | all$zone == 23,11,
                                                                        ifelse(all$zone == 13 | all$zone == 14,8,
                                                                               ifelse(all$zone == 4 | all$zone == 24,7,
                                                                                      ifelse(all$zone == 20,12,
                                                                                             ifelse(all$zone == 8 | all$zone == 27,9,'error'
                                                                                             ))))))))))))))
}

frequency_conversion <- function(c){
  ifelse(all$zone ==5 | all$zone == 25,'-50% CA',
         ifelse(all$zone == 11 | all$zone == 26,'Natural CA',
                ifelse(all$zone == 1 | all$zone == 21,'Daily',
                       ifelse(all$zone == 2 | all$zone == 22,'Daily',
                              ifelse(all$zone == 3 | all$zone == 16,'Daily',
                                     ifelse(all$zone == 6 | all$zone == 17,'Weekly',
                                            ifelse(all$zone == 7 | all$zone == 15,'Weekly',
                                                   ifelse(all$zone == 9 | all$zone == 18,'Weekly',
                                                          ifelse(all$zone == 10 | all$zone == 19,'Monthly',
                                                                 ifelse(all$zone == 12 | all$zone == 23,'Monthly',
                                                                        ifelse(all$zone == 13 | all$zone == 14,'Biweekly',
                                                                               ifelse(all$zone == 4 | all$zone == 24,'Biweekly',
                                                                                      ifelse(all$zone == 20,'Monthly',
                                                                                             ifelse(all$zone == 8 | all$zone == 27,'Biweekly','error'
                                                                                             ))))))))))))))
}

hypothesis_conversion <- function(df, hyp_column_name) {
  # Ensure that the zone column exists in the data frame
  if (!(hyp_column_name %in% colnames(df))) {
    stop(paste("Column", hyp_column_name, "not found in the data frame."))
  }

  # Create a new column 'treatment' based on the mapping
  df$hypothesis <- ifelse(grepl("hps",df[[hyp_column_name]]), 'high polygenic score',
                         ifelse(grepl("hgs",df[[hyp_column_name]]), 'high genetic swamping',
                                ifelse(grepl("ed",df[[hyp_column_name]]), 'edge',
                                       ifelse(grepl("gn",df[[hyp_column_name]]), 'GrENE-net',
                                              ifelse(grepl("col",df[[hyp_column_name]]), 'columbia',
                                                     ifelse(grepl("hml",df[[hyp_column_name]]), 'high mutation load',
                                                            ifelse(grepl("lml",df[[hyp_column_name]]), 'low mutation load',
                                                                   ifelse(grepl("lps",df[[hyp_column_name]]), 'low polygenic score',
                                                                          ifelse(grepl("lgs",df[[hyp_column_name]]), 'low genetic swamping',"wrong!")))))))))
  return(df)
}

frequency_discrete_conversion <- function(df, frequency_column) {
  # Ensure that the zone column exists in the data frame
  if (!(frequency_column %in% colnames(df))) {
    stop(paste("Column", frequency_column, "not found in the data frame."))
  }

  # Create a new column 'treatment' based on the mapping
  df$frequency_discrete <- ifelse(grepl("Daily",df[[frequency_column]]), 'daily',
                          ifelse(grepl("Weekly",df[[frequency_column]]), 'weekly',
                                 ifelse(grepl("Biweekly",df[[frequency_column]]), 'biweekly',
                                        ifelse(grepl("Monthly",df[[frequency_column]]), 'Monthly',
                                               ifelse(grepl("Natural CA",df[[frequency_column]]), 'natural frequency',
                                                      ifelse(grepl("-50% CA",df[[frequency_column]]), 'natural frequency',"wrong!"))))))
  return(df)
}

frequency_numeric <- function(df, frequency_numeric_column) {
  # Ensure that the zone column exists in the data frame
  if (!(frequency_numeric_column %in% colnames(df))) {
    stop(paste("Column", frequency_column, "not found in the data frame."))
  }

  # Create a new column 'treatment' based on the mapping
  df$frequency_numeric <- ifelse(grepl("Daily",df[[frequency_numeric_column]]), 2,
                         ifelse(grepl("\\bWeekly\\b",df[[frequency_numeric_column]], ignore.case = TRUE), 7,
                                ifelse(grepl("\\bBiweekly\\b",df[[frequency_numeric_column]], ignore.case = TRUE), 14,
                                       ifelse(grepl("Monthly",df[[frequency_numeric_column]]), 30,
                                              ifelse(grepl("Natural CA",df[[frequency_numeric_column]]), 40,
                                                     ifelse(grepl("-50% CA",df[[frequency_numeric_column]]), 40,"wrong!"))))))#made up the 40 thing... need to think about it more
  return(df)
}


abundance_discrete_conversion <- function(df, abundance_categorical_column) {
  # Ensure that the zone column exists in the data frame
  if (!(abundance_categorical_column %in% colnames(df))) {
    stop(paste("Column", frequency_column, "not found in the data frame."))
  }

  # Create a new column 'treatment' based on the mapping
  df$abundance_discrete <- ifelse(grepl("max",df[[abundance_categorical_column]]), "maximum",
                                 ifelse(grepl("med",df[[abundance_categorical_column]]), "medium",
                                        ifelse(grepl("min",df[[abundance_categorical_column]]), "minimum",
                                               ifelse(grepl("Natural CA",df[[abundance_categorical_column]]), "natural california",
                                                      ifelse(grepl("-50% CA",df[[abundance_categorical_column]]), "half of natural california","wrong!")))))
  return(df)
}



abundance_numeric <- function(df, abundance_numeric_column) {
  # Ensure that the zone column exists in the data frame
  if (!(abundance_numeric_column %in% colnames(df))) {
    stop(paste("Column", frequency_column, "not found in the data frame."))
  }

  # Create a new column 'treatment' based on the mapping
  df$abundance_numeric <- ifelse(grepl("max",df[[abundance_numeric_column]]), 1460,
                                 ifelse(grepl("med",df[[abundance_numeric_column]]), 860,
                                        ifelse(grepl("min",df[[abundance_numeric_column]]), 460,
                                               ifelse(grepl("Natural CA",df[[abundance_numeric_column]]), 260,
                                                      ifelse(grepl("-50% CA",df[[abundance_numeric_column]]), 130,"wrong!")))))
  return(df)
}





# hypothesis_conversion_base <- function(df, hypothesis_column_name) {
#   # Ensure that the zone column exists in the data frame
#   if (!(hypothesis_column_name %in% colnames(df))) {
#     stop(paste("Column", hypothesis_column_name, "not found in the data frame."))
#   }
#
#   # Create a new column 'treatment' based on the mapping
#   df$hypothesis <- ifelse(df[[hypothesis_column_name]] grepl("ed"), 'edge',
#                          ifelse(df[[hypothesis_column_name]] %in% c(11, 26), 'Natural CA',
#                                 ifelse(df[[hypothesis_column_name]] %in% c(1, 21), 'Daily min',
#                                        ifelse(df[[hypothesis_column_name]] %in% c(2, 22), 'Daily max',
#                                               ifelse(df[[hypothesis_column_name]] %in% c(3, 16), 'Daily med',
#                                                      ifelse(df[[hypothesis_column_name]] %in% c(6, 17), 'Weekly min',
#                                                             ifelse(df[[hypothesis_column_name]] %in% c(7, 15), 'Weekly max',
#                                                                    ifelse(df[[hypothesis_column_name]] %in% c(9, 18), 'Weekly med',
#                                                                           ifelse(df[[hypothesis_column_name]] %in% c(10, 19), 'Monthly max',
#                                                                                  ifelse(df[[hypothesis_column_name]] %in% c(12, 23), 'Monthly med',
#                                                                                         ifelse(df[[hypothesis_column_name]] %in% c(13, 14), 'Biweekly med',
#                                                                                                ifelse(df[[hypothesis_column_name]] %in% c(4, 24), 'Biweekly max',
#                                                                                                       ifelse(df[[hypothesis_column_name]] == 20, 'Monthly min',
#                                                                                                              ifelse(df[[hypothesis_column_name]] %in% c(8, 27), 'Biweekly min', 'error'
#                                                                                                              ))))))))))))))
# }


#' Hypothesis conversion function
#'
#' @return
#' @export
#'
#' @examples

