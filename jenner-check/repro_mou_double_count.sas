/* Three subscribers, two months each, with the column names from main.sas. */
data import;
 input subscriber_id $ period_id mou_onnet mou_offnet_mobile mou_offnet_fix mou_international;
 datalines;
A 1 10 20 5 1
A 2 10 20 5 1
B 1 100 50 0 0
B 2 100 50 0 0
C 1 0 30 0 10
C 2 0 30 0 10
;
run;

/* As written in main.sas, lines 71-72: each of the four sums appears twice. */
proc sql;
 create table as_written as
 select subscriber_id,
        sum(mou_onnet)+sum(mou_offnet_mobile)+sum(mou_offnet_fix)+sum(mou_international)+sum(mou_onnet)
        +sum(mou_offnet_mobile)+sum(mou_offnet_fix)+sum(mou_international) as mou
 from import group by subscriber_id;
 create table each_once as
 select subscriber_id,
        sum(mou_onnet)+sum(mou_offnet_mobile)+sum(mou_offnet_fix)+sum(mou_international) as mou
 from import group by subscriber_id;
 create table check as
 select a.subscriber_id, a.mou as mou_as_written, b.mou as mou_each_once
 from as_written a, each_once b where a.subscriber_id=b.subscriber_id;
quit;

proc print data=check noobs; run;
