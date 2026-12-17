# find /home/alber/Documents/data/r_packages/queimadas/bdqueimadas -type f -iname "*.csv" -exec wc -l {} \;

4070301 + #./csv/focos_br_todos-sats_2019.csv
5212991 + #./csv/focos_br_todos-sats_2020.csv
1301524 + #./csv/tmp/focos_br_todos-sats_2013.csv
3466400 + #./csv/tmp/focos_br_todos-sats_2025.csv
2562541 + #./csv/tmp/focos_br_todos-sats_2012.csv
966657  + #./csv/tmp/focos_br_todos-sats_2003.csv
1075007 + #./csv/tmp/focos_br_todos-sats_2005.csv
147234  + #./csv/tmp/focos_br_todos-sats_1999.csv
678259  + #./csv/tmp/focos_br_todos-sats_2006.csv
516138  + #./csv/tmp/focos_br_todos-sats_2011.csv
1149638 + #./csv/tmp/focos_br_todos-sats_2004.csv
427120  + #./csv/tmp/focos_br_todos-sats_2009.csv
1982629 + #./csv/tmp/focos_br_todos-sats_2016.csv
805851  + #./csv/tmp/focos_br_todos-sats_2002.csv
123454  + #./csv/tmp/focos_br_todos-sats_2000.csv
139223  + #./csv/tmp/focos_br_todos-sats_1998.csv
642398  + #./csv/tmp/focos_br_todos-sats_2008.csv
2864701 + #./csv/tmp/focos_br_todos-sats_2017.csv
1103841 + #./csv/tmp/focos_br_todos-sats_2010.csv
1855401 + #./csv/tmp/focos_br_todos-sats_2014.csv
1153804 + #./csv/tmp/focos_br_todos-sats_2007.csv
2638965 + #./csv/tmp/focos_br_todos-sats_2015.csv
299940  + #./csv/tmp/focos_br_todos-sats_2001.csv
8144824 + #./csv/focos_br_todos-sats_2024.csv
4676342 + #./csv/focos_br_todos-sats_2023.csv
4590403 + #./csv/focos_br_todos-sats_2022.csv
4435089 + #./csv/focos_br_todos-sats_2021.csv
1826082 + #./csv/focos_br_todos-sats_2018.csv
- 28 
#[1] 58856729

library(DBI)

sqlite_file <- "/home/alber/Documents/data/r_packages/queimadas/fire.sqlite"
stopifnot("Database file not found!" = file.exists(sqlite_file))
table_name <- "fire_foci"

db_con <- DBI::dbConnect(RSQLite::SQLite(), dbname = sqlite_file)
query <- paste0("SELECT COUNT(*) FROM ", table_name)
result <- DBI::dbGetQuery(db_con, query)
print(result)
# 1 58856729


