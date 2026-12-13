/* From MDRO1_Master_Patient_List_Redacted.sas: the %DeDup macro, unchanged.
   The XDRO/INEDSS key tables the original builds with %AddKeys (not in the repo) are replaced by small inline tables. */

data NoDup_XDRO_Keys;
	length Last_Name_Recode First_Name_Recode $12 Key1 Key2 $24;
	input Last_Name_Recode $ First_Name_Recode $ DOB :mmddyy10. Key1 $ Key2 $;
	format DOB mmddyy10.;
	Last_Name=Last_Name_Recode; First_Name=First_Name_Recode;
	datalines;
KHAN LAURA 03/04/1980 KHANLAURA1980 KHAN_LAU
FLOYD SHEILA 07/19/1955 FLOYDSHEILA1955 FLOYD_SHE
FLOYD SHEILA 07/19/1955 FLOYDSHEILA1955 FLOYD_SHE
NOVAK PETER 11/30/1971 NOVAKPETER1971 NOVAK_PET
LOPEZ MARIA 01/15/1966 LOPEZMARIA1966 LOPEZ_MAR
;
run;

data NoDup_INEDSS_Keys;
	length Last_Name_Recode First_Name_Recode $12 Key1 Key2 $24;
	input Last_Name_Recode $ First_Name_Recode $ DOB :mmddyy10. Key1 $ Key2 $;
	format DOB mmddyy10.;
	Last_Name=Last_Name_Recode; First_Name=First_Name_Recode;
	datalines;
KHAN LAURA 03/04/1980 KHANLAURA1980 KHAN_LAU
FLOYD SHEILA 07/19/1955 FLOYDSHEILA1955 FLOYD_SHE
NOVAK PETRA 11/30/1971 NOVAKPETRA1971 NOVAK_PET
OKAFOR JOHN 05/02/1990 OKAFORJOHN1990 OKAFOR_JO
;
run;

%macro DeDup(Key=);
%let DataList= XDRO INEDSS;

%let count=%sysfunc(countw("&DataList")); /*Loop over list of Datasets*/
	%do i = 1 %to &count;
		%let DataName=%scan(&DataList,&i);

/* de-duplicate each :Keys dataset by each Key */
proc sort data=NoDup_&DataName._Keys nodupkey out=NoDup_&DataName._&Key. dupout=Dupe_&DataName._&key.;
by &Key.;
run;

/* Sort again to prepare for merging */
proc sort data=NoDup_&DataName._&Key.;
by Last_Name_Recode First_Name_Recode DOB;
run;
	%end;

%mend DeDup;
%DeDup(Key=Key1);
%DeDup(Key=Key2);

proc print data=NoDup_XDRO_Key1 noobs; var Last_Name_Recode First_Name_Recode DOB Key1; run;
proc print data=Dupe_XDRO_Key1 noobs; var Last_Name_Recode First_Name_Recode DOB Key1; run;
proc print data=NoDup_INEDSS_Key2 noobs; var Last_Name_Recode First_Name_Recode DOB Key2; run;
