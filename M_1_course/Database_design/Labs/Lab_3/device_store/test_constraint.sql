\set RED    `printf '\033[31m'`
\set GREEN  `printf '\033[32m'`
\set RESET  `printf '\033[0m'`

\echo :RED '--- T1: пристрій 2024 р. продається у 2023 (має впасти, умова 1)' :RESET 
BEGIN; INSERT INTO sale VALUES ('SA100002','Samsung Galaxy S24','CL500003','2023-06-01',1,34999); ROLLBACK;
\echo

\echo :RED '--- T2: продавець = клієнт (має впасти, умова 2)' :RESET 
BEGIN; INSERT INTO client VALUES ('SA100002','Продавець Він Же','+380000000000');
INSERT INTO sale VALUES ('SA100002','Dell XPS 13','SA100002','2026-10-01',1,49999); ROLLBACK;
\echo

\echo :RED '--- T3: аксесуар клієнту без основного пристрою (має впасти, умова 3)' :RESET 
BEGIN; INSERT INTO sale VALUES ('SA100003','Samsung Galaxy Buds FE','CL500003','2026-10-01',1,3499); ROLLBACK;
\echo

\echo :RED '--- T4: аксесуар (PowerBank), а основний пристрій (Redmi) куплено ПІЗНІШЕ (має впасти, умова 3)' :RESET 
BEGIN; INSERT INTO sale VALUES ('SA100003','Xiaomi 20000mAh PowerBank','CL500004','2026-09-01',1,999); ROLLBACK;
\echo

\echo :GREEN '--- T5: аксесуар клієнту, що вже купив iPhone 15 (має пройти)' :RESET 
BEGIN; INSERT INTO sale VALUES ('SA100003','Samsung Galaxy Buds FE','CL500002','2026-10-01',1,3499); SELECT 'OK' AS result; ROLLBACK;
\echo

\echo :GREEN '--- T6: не аксесуар, без обмежень (має пройти)' :RESET 
BEGIN; INSERT INTO sale VALUES ('SA100003','Dell XPS 13','CL500001','2026-10-01',1,49999); SELECT 'OK' AS result; ROLLBACK;
\echo

\echo :RED '--- T7: UPDATE існуючого продажу на дату до випуску (має впасти)' :RESET 
BEGIN; UPDATE sale SET sale_date='2020-01-01' WHERE device_name='iPhone 15'; ROLLBACK;