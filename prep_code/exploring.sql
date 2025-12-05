
-- QUERY: daily_dau

SELECT date,
       COUNT(DISTINCT user_id) as dau
FROM sessions
GROUP By 1;


-- QUERY: daily_dau_wkd

SELECT date,
       extract(isodow from date) as weekday,
       COUNT(DISTINCT user_id) as dau
FROM sessions
GROUP By 1, 2;


-- QUERY: daily_dau_wkd_country

with unq_country as(
select user_id,
       country
FROM users
GROUP BY 1, 2
),
country_data AS(
SELECT t1.date, t1.user_id, t2.country
FROM sessions t1
JOIN unq_country t2
ON t1.user_id = t2.user_id
)
SELECT date,
       extract(isodow from date) as weekday,
       COUNT(DISTINCT user_id) as dau,
       country
FROM country_data
GROUP By 1, 2, 4;


-- QUERY: weekly_wau

SELECT extract('week' from date) as year_week,
       extract('year' from date) as year,
       count(DISTINCT user_id) as wau
FROM sessions
GROUP BY 1, 2;


-- QUERY: monthly_mau

SELECT extract('month' from date) as month,
       extract('year' from date) as year,
       count(DISTINCT user_id) as mau
FROM sessions
GROUP BY 1, 2;


-- QUERY: new_users_day

SELECT signup_date,
       extract(isodow from signup_date) as weekday,
       count(*) as new_users
FROM users
GROUP BY 1, 2;


-- QUERY: new_users_week

SELECT extract('week' from signup_date) as year_week,
       extract('year' from signup_date) as year,
       count(*) as new_users
FROM users
GROUP BY 1, 2;


-- QUERY: experiments_meta

SELECT *,
      date_part('week', start_date) as week_start,
      extract('year' from start_date) as year
FROM experiments;


-- QUERY: avg_session_length

SELECT AVG(case when lessons_completed <= 0 then 0 
            else time_spent_min/lessons_completed end) as avg_time,
       user_type
FROM sessions
GROUP BY 2;


-- QUERY: avg_session_daily_exp
with user_assg as(
SELECT t1.*,
       t2.experiment_id,
       t2.variant
FROM users t1
LEFT JOIN assignments t2
ON t1.user_id = t2.user_id
),
exp_info as(
select t1.*,
       t2.start_date,
       t2.end_date,
       t2.experiment_id
FROM user_assg t1
JOIN experiments t2
ON t1.experiment_id = t2.experiment_id
)
SELECT t1.date,
       AVG(t1.time_spent_min) as avg_time,
       t1.user_type,
       t2.variant,
       min(t2.start_date) as start_time,
       max(t2.end_date) as end_time
FROM sessions t1
JOIN exp_info t2
ON t1.user_id = t2.user_id
WHERE t2.experiment_id = 'A1'
GROUP BY 1, 3, 4;


-- QUERY: avg_session_length_country

with unq_country as(
select user_id,
       country
FROM users
GROUP BY 1, 2
),
country_data AS(
SELECT t1.date, t1.user_id, t1.user_type, 
       t1.lessons_completed, t1.time_spent_min, t2.country
FROM sessions t1
JOIN unq_country t2
ON t1.user_id = t2.user_id
)
SELECT AVG(time_spent_min) as avg_time,
       user_type,
       country
FROM country_data
GROUP BY 2, 3;


-- QUERY: avg_session_length_country_date

with unq_country as(
select DISTINCT user_id,
       country
FROM users
),
country_data AS(
SELECT t1.date, t1.user_id, t1.user_type, 
       t1.lessons_completed, t1.time_spent_min, t2.country
FROM sessions t1
JOIN unq_country t2
ON t1.user_id = t2.user_id
)
SELECT date,
       AVG(time_spent_min) as avg_time,
       user_type,
       country
FROM country_data
GROUP BY 1, 3, 4;


-- QUERY: lessons_start_compl

SELECT date,
       avg(lessons_started) as avg_lessons_started,
       avg(lessons_completed) as avg_lessons_completed,
       sum(lessons_started) as total_lessons_started,
       sum(lessons_completed) as total_lessons_completed,
       user_type
FROM sessions
GROUP BY 1, 6;


-- QUERY: survival_data

with active_days as(
SELECT t1.user_id,
       date(max(t1.date)) as max_date,
       date(min(t2.signup_date)) as signup_date,
       max(t1.date)-min(t2.signup_date) as days_since_signup
FROM sessions t1
JOIN users t2
ON t1.user_id = t2.user_id
--and t1.user_id in (select user_id from users where signup_date between '2024-01-01' and '2024-01-02')
GROUP BY 1
),



active_dates as (
select t1.user_id,
       t1.days_since_signup,
       t2.date_act2
from active_days t1
full join generate_series(0, (select max(days_since_signup) from active_days), 1) t2(date_act2)
on t1.days_since_signup >= t2.date_act2
)

select count(distinct user_id) as total_users,
       date_act2 as days_since_signup
from active_dates
group by 2
order by 2;


-- QUERY: retention_data

with days_since as(
SELECT t1.user_id,
       t1.date - t2.signup_date as active_since_signup
FROM sessions t1
JOIN users t2
ON t1.user_id = t2.user_id
and t1.user_id in (select user_id from users where signup_date between '2025-02-01' and '2025-03-01')
)

SELECT count(*) as num_users,
       active_since_signup
FROM days_since
group by 2
order by 2;






