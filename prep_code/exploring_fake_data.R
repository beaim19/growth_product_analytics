
library(readr)
library(stringr)
library(data.table)
library(ggplot2)

# File and function to read the SQL queries
sql_all <- read_file('C:\\Users\\bimoreno\\Documents\\Other\\Shiny Projects\\duolingo_like\\sql\\exploring.sql')

# connection
con <- dbConnect(duckdb(), "app_data_DUO_duck.db")

extract_query <- function(name){
  pattern <- paste0('(?s)-- QUERY: ', name, "\\s*(.*?)\\s*(?=-- QUERY:|$)")
  str_match(sql_all, pattern)[,2]
}


# A) USER GROWTH & ACTIVITY ====================================================

# 1 - Daily active users (DAU) -------------------------------------------------

sql_dau <- extract_query('daily_dau')
data_dau <- dbGetQuery(con, sql_dau)

ggplot(data = data_dau,
       aes(x = date, y = dau))+
  geom_line()

# By week day
sql_dau_wkd <- extract_query('daily_dau_wkd')
data_dau_wk <- dbGetQuery(con, sql_dau_wkd)
setDT(data_dau_wk)
data_dau_wk[,
            wkd_gr := ifelse(weekday %in% 1:5, 'week', 'weekend')]

ggplot(data = data_dau_wk,
       aes(x = date, y = dau, group = wkd_gr, color = wkd_gr))+
  geom_line()

ggplot(data = data_dau_wk,
       aes(x = weekday, y = dau, group = weekday))+
  geom_boxplot()

# with countries
sql_dau_wkd_country <- extract_query('daily_dau_wkd_country')
data_dau_wk_country <- dbGetQuery(con, sql_dau_wkd_country)
setDT(data_dau_wk_country)
data_dau_wk_country[,
            wkd_gr := ifelse(weekday %in% 1:5, 'week', 'weekend')]

ggplot(data = data_dau_wk_country,
       aes(x = date, y = dau, group = wkd_gr, color = wkd_gr))+
  geom_line()+
  facet_wrap(.~country)


# 2.a - Weekly active users (WAU) ----------------------------------------------
sql_wau <- extract_query('weekly_wau')
data_wau <- dbGetQuery(con, sql_wau)
setDT(data_wau)

ggplot(data = data_wau, 
       aes(x = year_week, y = wau))+
  geom_point()+
  facet_wrap(.~year)


# 2.b - Monthly Active Users (MAU) ---------------------------------------------
sql_mau <- extract_query('monthly_mau')
data_mau <- dbGetQuery(con, sql_mau)
setDT(data_mau)

ggplot(data = data_mau, 
       aes(x = month, y = mau))+
  geom_point()+
  facet_wrap(.~year)


# 3.a - New Users per Day ------------------------------------------------------
sql_new_users <- extract_query('new_users_day')
new_us_data <- dbGetQuery(con, sql_new_users)
setDT(new_us_data)
new_us_data[,
            wkd_gr := ifelse(weekday %in% 1:5, 'week', 'weekend')]

ggplot(data = new_us_data,
       aes(x = signup_date, y = new_users, fill = wkd_gr))+
  geom_bar(stat = 'identity')+
  geom_smooth()


# 3.b - New Users per Week -----------------------------------------------------
sql_new_users_wk <- extract_query('new_users_week')
new_us_wk_data <- dbGetQuery(con, sql_new_users_wk)
setDT(new_us_wk_data)


# add date from experiments in the app
sql_exp <- extract_query('experiments_meta')
exp_meta <- dbGetQuery(con, sql_exp)
setDT(exp_meta)

ggplot(data = new_us_wk_data,
       aes(x = year_week, y = new_users))+
  geom_bar(stat = 'identity')+
  geom_vline(data = exp_meta[name == 'Shorter onboarding'], color = 'red',
             aes(xintercept = week_start))+
  geom_vline(data = exp_meta[name == 'New UI'], color = 'blue',
             aes(xintercept = week_start))+
  facet_wrap(.~year, strip.position = 'bottom')+
  theme(strip.background = element_blank(),
        strip.placement = 'outside')


# B) ENGAGEMENT METRICS ========================================================

# 4- Average session length ----------------------------------------------------
sql_avg_sess <- extract_query('avg_session_length')
sql_avg_sess_data <- dbGetQuery(con, sql_avg_sess)
setDT(sql_avg_sess_data)

ggplot(data = sql_avg_sess_data,
       aes(x = user_type, y = avg_time))+
  geom_bar(stat = 'identity')


# with variant
sql_avg_sess_var <- extract_query('avg_session_daily_exp')
sql_avg_sess_var_data <- dbGetQuery(con, sql_avg_sess_var)
setDT(sql_avg_sess_var_data)

ggplot(data = sql_avg_sess_var_data,
       aes(x = date, y = avg_time, color = user_type))+
  geom_line()

ggplot(data = sql_avg_sess_var_data,
       aes(x = date, y = avg_time, color = user_type))+
  geom_line()+
  geom_vline(data = sql_avg_sess_var_data,
             color = 'red',
             aes(xintercept = start_time))+
  geom_text(mapping = NULL, data = NULL, 
            label = 'Double Points Test', 
            x = sql_avg_sess_var_data$start_time[1], 
            y = max(sql_avg_sess_var_data$avg_time),
            hjust = -0.1, show.legend = FALSE)
# too wide in the beginning the avg time, why?

# with country
sql_avg_sess_cn <- extract_query('avg_session_length_country')
sql_avg_sess_cn_data <- dbGetQuery(con, sql_avg_sess_cn)
setDT(sql_avg_sess_cn_data)

ggplot(data = sql_avg_sess_cn_data,
       aes(x = country, y = avg_time, fill = user_type))+
  geom_bar(stat = 'identity', position = 'dodge')+
  scale_fill_manual(values = c('casual' = 'grey',
                               'power' = 'darkgrey',
                               'regular' = 'lightgrey'))

# by country and date
sql_avg_sess_cn_dt <- extract_query('avg_session_length_country_date')
sql_avg_sess_cn_dt_data <- dbGetQuery(con, sql_avg_sess_cn_dt)
setDT(sql_avg_sess_cn_dt_data)

ggplot(data = sql_avg_sess_cn_dt_data,
       aes(x = date, y = avg_time, color = user_type))+
  geom_line()+
  facet_wrap(.~country)



# 5- Distribution session length -----------------------------------------------
ggplot(data = sql_avg_sess_var_data,
       aes(x = avg_time, fill = user_type))+
  geom_histogram()

# in all countries behaviour of user type is very similar



# 6- Lessons start and completed per day ---------------------------------------
sql_num_lessons_ut <- extract_query('lessons_start_compl')
sql_num_lessons_ut_data <- dbGetQuery(con, sql_num_lessons_ut)
setDT(sql_num_lessons_ut_data)

sql_num_lessons_ut_data_long <- melt(sql_num_lessons_ut_data,
                                     id.vars = c('date', 'user_type'),
                                     measure.vars = patterns('^total_lessons|^avg_lessons'),
                                     variable.name = 'lesson_type',
                                     value.name = 'num_lessons')

ggplot(data = sql_num_lessons_ut_data_long[lesson_type %in% c('total_lessons_started',
                                                              'total_lessons_completed')],
       aes(x = date, y = num_lessons, color = lesson_type))+
  geom_line()+
  facet_wrap(.~user_type)

ggplot(data = sql_num_lessons_ut_data_long[lesson_type %in% c('avg_lessons_started',
                                                              'avg_lessons_completed')],
       aes(x = date, y = num_lessons, color = lesson_type))+
  geom_line()+
  facet_wrap(.~user_type)



# 7- Completion rate -----------------------------------------------------------

sql_num_lessons_ut_data[,
                        completion_rate := total_lessons_started/total_lessons_completed]

sql_num_lessons_ut_data_longCR <- melt(sql_num_lessons_ut_data,
                                     id.vars = c('date', 'user_type'),
                                     measure.vars = patterns('completion_rate'),
                                     variable.name = 'lesson_type',
                                     value.name = 'rate')
ggplot(data = sql_num_lessons_ut_data_longCR,
       aes(x = date, y = rate, color = user_type))+
  geom_line()
# completion rate is lower for power users



# C) RETENTION & COHORT ========================================================

# 8- Retention curve -----------------------------------------------------------

sql_ret_c <- extract_query('retention_data')
sql_ret_c_data <- dbGetQuery(con, sql_ret_c)
setDT(sql_ret_c_data)

setorder(sql_ret_c_data, active_since_signup)

sql_ret_c_data[,
               retention := 100*num_users/num_users[which(active_since_signup == 0)]]


ggplot(data = sql_ret_c_data,
       aes(x = active_since_signup, y = retention))+
  geom_line()



# 9- Cohort heatmap ------------------------------------------------------------



# D) FUNNEL/CONVERSION =========================================================

# 10. Onboarding funnel --------------------------------------------------------

# Funnel bars 










