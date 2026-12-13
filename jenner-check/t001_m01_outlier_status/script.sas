/* From M01_Report_Summary_Redacted.sas: outlier status and outlier-change tables.
   The Outcomes table the original reads from disk is replaced by a small inline table. */
%let Previous = 22;
%let Current  = 23;

data Outcomes_In;
	input TQIPID $ Cohort $ Outcome ORPrev ORCur HLFlagPrev $ HLFlagCur $;
	rename ORPrev=OR&Previous. ORCur=OR&Current. HLFlagPrev=HLFlag&Previous. HLFlagCur=HLFlag&Current.;
	datalines;
A01 AllPt 1 1.1 1.2 . .
A02 AllPt 1 4.5 0.2 High Low
A03 AllPt 1 0.2 4.8 Low High
A04 AllPt 1 2.0 3.9 . High
A05 AllPt 1 . . . .
A06 AllPt 1 0.9 . . .
A01 Blt 2 1.0 1.0 . .
A02 Blt 2 3.6 3.7 High High
A03 Blt 2 0.3 1.1 Low .
A04 Blt 2 1.4 0.2 . Low
;
run;

data OutlierStatus(keep=TQIPID Cohort Outcome OutlierChange HLFlag&Previous. HLFlag&Current.
                        HLFlag&Previous.  HLFlag&Current. OR&Previous. OR&Current. ); 
    length HLFlag&Previous HLFlag&Current $12;
	set Outcomes_In;

	if OR&Previous. IN (., .N)	then HLFlag&Previous	= 'NA'; else
	if HLFlag&Previous.	='' 	then HLFlag&Previous	= 'Avg';

	if OR&Current. IN (., .N) 	then HLFlag&Current		= 'NA'; else
	if HLFlag&Current.	='' 	then HLFlag&Current		= 'Avg';
	OutlierChange=compress(cat(HLFlag&Previous.,':',HLFlag&Current.));
    proc sort; by Outcome Cohort TQIPID;
run;

proc sql ;
	create table OutlierChanges as
	select Outcome, Cohort, count(*) 		as n 'Sites',
		sum(OutlierChange IN (	'Avg:High','Avg:Low','High:Avg','Low:Avg','High:Low','Low:High')) as Changes 'Outlier Changes',
		calculated Changes/count(*) 					as ChangedSitePercent '% Changed (Sites)' format=percent10.2,
		sum(HLFlag&Current.='Avg') 						as Avg,
		sum(HLFlag&Current.='Low') 						as Low,
		sum(HLFlag&Current.='High') 					as High,
		sum(HLFlag&Current.='NA')						as NA,
		sum(OutlierChange= 'Avg:High')	 				as AvgHigh  	'Avg:High',
		sum(OutlierChange= 'Avg:Low') 	 				as AvgLow   	'Avg:Low',
		sum(OutlierChange='High:Avg')					as HighAvg 		'High:Avg',
		sum(OutlierChange= 'Low:Avg')					as LowAvg   	'Low:Avg',
		sum(OutlierChange='High:Low')	 				as HighLow 		'High:Low',
		sum(OutlierChange= 'Low:High')					as LowHigh  	'Low:High',
		sum(OutlierCHange IN ('Low:High','High:Low')) 	as Extreme		'Extreme Changes'
	from OutlierStatus
	where 	OR&Previous. is not missing AND 
			OR&Current.  is not missing	
	group by Outcome, Cohort
	order by Outcome,Cohort
;
quit;

proc sql ;
	create table OutlierPercent as
	select Outcome, Cohort 'Cohort',
		sum(HLFlag&Current ='Avg')		/ sum(HLFlag&Current. IN ('Avg' 'High' 'Low'))  as Avg 		format=percent10.2,
		sum(HLFlag&Current ='High')		/ sum(HLFlag&Current. IN ('Avg' 'High' 'Low'))  as High 	format=percent10.2,
		sum(HLFlag&Current ='Low')		/ sum(HLFlag&Current. IN ('Avg' 'High' 'Low'))  as Low		format=percent10.2
	from OutlierStatus
	where OR&Current is not null
	group by  Outcome, Cohort
	order by Outcome, Cohort
;  
quit;

proc print data=OutlierChanges label noobs; run;
proc print data=OutlierPercent label noobs; run;
