C*
C*	USER_ACCOUNTNG_CLD.FOR
C*	This types out the Date, Username and Text of any USER messages in the
C*	ACCOUNTING file. It can also type out image records. The image record will
C*	include the exit istatus if it was not 0.
C*
C*	This program must be called as a defined command. 
C*
C*	USER_ACCOUNTNG_CLD [infile]
C*			/USER_FILTER=(user1[,user2,...]) 
C*			/ACCOUNT_FILTER=(accont1[,account2,...])
C*			/SEARCH_STRING=string
C*			/IMAGES
C*			/SINCE[=datetime]
C*			/BEFORE[=datetime]
C*			/OUTPUT[=filename]
C*			/LOG
C*			/PID
C*			/CONFIRM ! CQF - Part of Common Qualifiers
C*			/EXCLUDE ! CQF
C*			/BYOWNER ! CQF
C*
C*	infile defaults to SYS$MANAGER:ACCOUNTNG.DAT
C*	The /IMAGES qualifer will cause image records to be displayed, the default is /NOIMAGES
C*	The /PID qualifier will display the PID for each record, the default is /NOPID
C*	Note that the /ACCOUNT_FILTER is the VMS SYSUAF Account, not the portfolio
C*	Both /USER_FILTER and /ACCOUNT_FILTER can use wildcard characters and can
C*	contain lists.
C*	The /SEARCH_STRING must be a single word, spaces or tabs are not allowed unless the
C*	string is within quotes. The matching is case blind.
C*	If the /SEARCH_STRING is present then both the User Message and the Imagename
C*	are searched for the string. The search string has wildcard characters added to the
C*	start and end of the string automatically.
C*	
C*	Example;
C*
C*	$ user_account /search=publickey
C*	   Date     Time	Username     Text
C*	----------- ----------- ------------ ----
C*	10-MAR-2016 16:14:25.77 xxxxxxx      SSH event: SUCCESS; authentication method:
C*                                           publickey; remote client username: xxxxxxxx(
C*                                           LOCAL); local server username: xxxxxx
C*

	options/extend_source
	implicit none

C*
	include 'USER_ACCOUNTNG_CLD.INC/list'
	INCLUDE '($LIBDTDEF)/list'
	include '(cli$routines)/list'
	include '($cqualdef)/list'
	include '(util$routines)/list'
	include '($rmsdef)'
	include '($libclidef)'


C******************************************************************************


	INTEGER*2	ACR_TYPE,
	1		LEN,
	1		DO_IMAGE,
	1		I,
	1		N

	INTEGER*4	ISTATUS

	character*255	infile,file_name,outfile,prompt_long,prompt_short

	integer		outfile_len
	logical		log,do_statistics

	INTEGER		str$upcase
	EXTERNAL	CLI$_PRESENT,
	1		CLI$_DEFAULTED,
	1		CLI$_COMMA,
	1		str$upcase

	external	UTIL$_QUICONACT,UTIL$_FILFAIMAT
	external	UTIL$_QUIPRO,LIB$_NEGANS

	integer*4	LIB$FIND_FILE,LIB$FIND_FILE_END,str$trim
	external	LIB$FIND_FILE,LIB$FIND_FILE_END,str$trim

	integer*4	input_flags, ignore_flags, output_flags
	integer*4	context_cqual,context_find_file,current_form,file_name_len

	integer		loop_for_list

	integer*4	since_quadword(2)
	integer*4	before_quadword(2)

	integer*4	default_date_bits

	integer*2	LIB$FORMAT_DATE_TIME,LIB$INIT_DATE_TIME_CONTEXT, lib$convert_date_string


	HEADING = .false.


	call lib$getdvi(dvi$_devbufsiz,,'SYS$COMMAND',screen_width)

	default_date_bits = 64 ! bits 0 through 7 are defaulted.

C
C	Get our qualifiers and parameters
C

	istatus = CLI$GET_VALUE('infile',infile)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	istatus = CLI$GET_VALUE('outfile',outfile,outfile_len)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	username_filter_count = 0
	loop_for_list = 1
	do while (loop_for_list .eq. 1)
		IF (CLI$PRESENT ('USERNAME_FILTER') .EQ. %LOC (CLI$_PRESENT)) THEN
			username_filter_count = username_filter_count + 1
			if (username_filter_count .gt. 100) call lib$stop(%val(4))
			ISTATUS = CLI$GET_VALUE ('USERNAME_FILTER',
	1			USERNAME_FILTER(username_filter_count),
	1			USERNAME_FILTER_LEN(username_filter_count))
			IF (.NOT. ISTATUS .AND. ISTATUS .NE. %loc(CLI$_COMMA)) CALL LIB$STOP (%VAL(ISTATUS))
			if (ISTATUS .NE. %loc(CLI$_COMMA)) loop_for_list = 0
			istatus = str$upcase(USERNAME_FILTER(username_filter_count),USERNAME_FILTER(username_filter_count))
			IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))
		else
			loop_for_list = 0
		endif
	end do

	account_filter_count = 0
	loop_for_list = 1
	do while (loop_for_list .eq. 1)
		IF (CLI$PRESENT ('ACCOUNT_FILTER') .EQ. %LOC (CLI$_PRESENT)) THEN
			account_filter_count = account_filter_count + 1
			if (account_filter_count .gt. 100) call lib$stop(%val(4))
			ISTATUS = CLI$GET_VALUE ('ACCOUNT_FILTER',
	1			ACCOUNT_FILTER(account_filter_count),
	1			ACCOUNT_FILTER_LEN(account_filter_count))
			IF (.NOT. ISTATUS .AND. ISTATUS .NE. %loc(CLI$_COMMA)) CALL LIB$STOP (%VAL(ISTATUS))
			if (ISTATUS .NE. %loc(CLI$_COMMA)) loop_for_list = 0
		else
			loop_for_list = 0
		endif
	end do

	IF (CLI$PRESENT ('IMAGES') .EQ. %LOC (CLI$_PRESENT)) THEN
		do_image = 1
	else
		do_image = 0
	endif

	IF (CLI$PRESENT ('PID') .EQ. %LOC (CLI$_PRESENT)) THEN
		do_pid = 1
	else
		do_pid = 0
	endif

C
C	If the ueser specified /SEARCH_STRING=x then make sure it starts
C	and ends with a *
C
	IF (CLI$PRESENT ('SEARCH_STRING') .EQ. %LOC (CLI$_PRESENT)) THEN
		ISTATUS = CLI$GET_VALUE ('SEARCH_STRING',search_string,search_string_len)
		IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))
		istatus = str$upcase(search_string,search_string)
		IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

		if (search_string(1:1) .ne. '*') then
			search_string = '*'//search_string
			search_string_len = search_string_len + 1
		endif
		if (search_string(search_string_len:search_string_len)
	1		.ne. '*') then
			search_string_len = search_string_len + 1
			search_string(search_string_len:search_string_len) = '*'
		endif
	else
		search_string = '*'
		search_string_len = 0
	endif


	IF (CLI$PRESENT ('LOG') .EQ. %LOC (CLI$_PRESENT)) THEN
		log = .true.
	else
		log = .false.
	endif

	IF (CLI$PRESENT ('statistics') .EQ. %LOC (CLI$_PRESENT)) THEN
		call lib$init_timer()
		do_statistics = .true.
	else
		do_statistics = .false.
	endif


	IF (CLI$PRESENT ('SINCE') .EQ. %LOC (CLI$_PRESENT)) THEN
		ISTATUS = CLI$GET_VALUE ('SINCE',since_time,)
		IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))
	else
		since_time = '17-NOV-1858 00:00:00.00'
	endif

	IF (CLI$PRESENT ('BEFORE') .EQ. %LOC (CLI$_PRESENT)) THEN
		ISTATUS = CLI$GET_VALUE ('BEFORE',before_time,)
		IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))
	else
		before_time = '25-DEC-8663 11:33:19.99'
	endif

C
C	Convert the Since and Before times to Quad Words
C

	istatus = lib$convert_date_string(since_time,since_quadword,,default_date_bits)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))
	istatus = lib$convert_date_string(before_time,before_quadword,,default_date_bits)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

C
C	Set the format we want the date in;
C	YYYYMMDDHHMMSSCC
C

	ISTATUS = LIB$INIT_DATE_TIME_CONTEXT (DATE_CONTEXT,LIB$K_OUTPUT_FORMAT,
	1	'|!Y4!MN0!D0!H04!M0!S0!C2|')
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

C
C	Convert the Quad Words into ASCII dates in the format we just defined
C

	ISTATUS = LIB$FORMAT_DATE_TIME (
	1	since_time, since_quadword,date_context,,LIB$M_DATE_FIELDS)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	ISTATUS = LIB$FORMAT_DATE_TIME (
	1	before_time, before_quadword,date_context,,LIB$M_DATE_FIELDS)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))


C
C	The input_flags are the items we defined in the CLD that we
C	will use to decie what we want to use as a qualifier.
C	You must specify CREATED, MODIFIED, BACKUP and EXPIRED.
C
C	Note that I used "+" here instead of ".or." - either works,
C	but when setting flags "+" seems to read better than ".or."
C

	input_flags = UTIL$M_CQF_CONFIRM + UTIL$M_CQF_EXCLUDE +
C*			1	UTIL$M_CQF_BEFORE + UTIL$M_CQF_SINCE + - cannot use these since they are used to select records
	2	UTIL$M_CQF_CREATED + UTIL$M_CQF_MODIFIED +
	3	UTIL$M_CQF_EXPIRED + UTIL$M_CQF_BACKUP +
	4	UTIL$M_CQF_BYOWNER
!	Note that these next two qualifiers were not avaialbe
!	in older versions of vms
	5	+ UTIL$M_CQF_UPDATE_DATA
	6	+ UTIL$M_CQF_ACCESSED

C
C	If any of the 9 items are not included in input_flags then put them
C	in ignore_flags. So define ignore_flags as everything then subtract
C	input_flags so any changes made to input_flags is automatically
C	reflected in ignore_flags
C

	ignore_flags = UTIL$M_CQF_CONFIRM .or. UTIL$M_CQF_EXCLUDE .or.
	1	UTIL$M_CQF_BEFORE .or. UTIL$M_CQF_SINCE .or.
	2	UTIL$M_CQF_CREATED .or. UTIL$M_CQF_MODIFIED .or.
	3	UTIL$M_CQF_EXPIRED .or. UTIL$M_CQF_BACKUP .or.
	4	UTIL$M_CQF_BYOWNER
!	Note that these next two qualifiers were not avaialbe
!	in older versions of vms
	5	+ UTIL$M_CQF_UPDATE_DATA
	6	+ UTIL$M_CQF_ACCESSED

	ignore_flags = ignore_flags - input_flags

	current_form = UTIL$K_CQF_SHORT

	
C
C	Iniitate the Common Qualifiers File Parse passing it the
C	input_flags and getting the context and output_flags back
C
	ISTATUS = UTIL$CQUAL_FILE_PARSE(input_flags,context_cqual,output_flags)
	if (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))


50	ISTATUS = lib$find_file(infile,file_name,context_find_file)
	if (istatus .eq. rms$_nmf) goto 999
	if (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	istatus = str$trim(file_name,file_name,file_name_len)

	prompt_short = 'Process '// file_name(1:file_name_len) // '? [N]'
	prompt_long = 'Do you want to process the file ' // file_name(1:file_name_len) // '? [N]'

	ISTATUS = UTIL$CQUAL_FILE_MATCH(context_cqual,,
	1	file_name,
	2	prompt_short(1:14+file_name_len),	! The 14 should change based on the text in prompt_short
	3	prompt_long(1:39+file_name_len),,	! The 24 should change based on the text in prompt_long
	4	current_form,				! This is read/write allowing the user to change it
	5	ignore_flags)
	if (istatus .eq. %loc(util$_quiconact)) output_flags = output_flags - UTIL$M_CQF_CONFIRM ! User typed All, turn off prompt
	if (istatus .eq. %loc(util$_quipro)) goto 999		! User typed Q or CTRL-Z
	if (istatus .eq. %loc(lib$_negans)) goto 50		! User entered N
	if (istatus .eq. %loc(UTIL$_FILFAIMAT)) goto 50		! File did not match the qualifiers
	if (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))		! Something else failed

	if (log) type *, 'Now Processing ',file_name(1:file_name_len)
	
C*
C*	Open the input file File
C*
	OPEN (UNIT=1, FILE=file_name,
	1	STATUS='OLD',READONLY,SHARED)

C
C	Open the output file
C
	open (unit=6, file=outfile(1:outfile_len),
	1	STATUS='NEW', recl=screen_width+1,form='FORMATTED')

60	READ (1,100,END=900) LEN, MYACR.ACR_STRING
100	FORMAT (Q,A)

C*
C*	Extract the Record Type Field.
C*
	CALL MVBITS (MYACR.DEF.ACR$W_TYPE,1,7,ACR_TYPE,0)

C*			     
C*	Determine the Record Type and process the appropriate packet types.
C*
	IF (ACR_TYPE .EQ. ACR$K_USER) THEN

		CALL USER_DATA_CLD		! USER Packets
	ENDIF

	IF (ACR_TYPE .EQ. ACR$K_IMGDEL .AND. DO_IMAGE .NE. 0) THEN

		CALL RESOURCE_IMAGE_CLD
	ENDIF

	GOTO 60

900	CLOSE (UNIT=1)
	CLOSE (UNIT=6)
	goto 50

999	ISTATUS = lib$find_file_end(context_find_file)	   ! Close down the Find File
	if (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))
	ISTATUS = UTIL$CQUAL_FILE_ENd(context_cqual)	     ! close down the Common Qualifiers
	if (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	if (do_statistics) then
		write (6,*)
		write (6,*) 'Stats for this command;'
		call lib$show_timer()
	endif


	END

C****************************************************************************
C*
C*	This routine prints out the heading if it was not already printed
C*	Both HEADING and DO_PID are logicals in the common area

	subroutine do_heading()

	include 'USER_ACCOUNTNG_CLD.INC'

	IF (.not. HEADING) THEN
		IF (DO_PID) THEN
			WRITE (6,202)
			WRITE (6,203)
		ELSE
			WRITE (6,200)
			WRITE (6,201)
		ENDIF
		HEADING = .true.
	ENDIF

200	FORMAT ('    Date     Time        Username     Text')
201	FORMAT (' ----------- ----------- ------------ ----')
202	FORMAT ('    Date     Time        Username     PID      Text')
203	FORMAT (' ----------- ----------- ------------ -------- ----')

	return
	end
C*****************************************************************************

C*
C*	This routine accesses the ID and User Data Packets of a record of
C*	type ACR$K_USER.
C*

	SUBROUTINE USER_DATA_CLD
	IMPLICIT NONE
C*
	include 'USER_ACCOUNTNG_CLD.INC'
	INCLUDE '($LIBDTDEF)'

C******************************************************************************


	RECORD /PACKET/ PKT(2)

	INTEGER*2	P_TYPE(2)
	INTEGER*2	SIZE,START_POS,END_POS,TEXT_OUT_LEN
	CHARACTER*1	SZ
	CHARACTER*12	USERNAME,ACCOUNT
	CHARACTER*27	DATE_OUT
	INTEGER		FIELD_LEN,
     +			OFFSET
	INTEGER*4	DATE_LEN

	integer		report_it

	integer		check_username,check_account,check_string
	integer		istatus,sys$asctim

	integer		lib$format_date_time
	INTEGER		IPID_SIZE
	character*23	tmp_time
	character*512	tmp_string

	EQUIVALENCE (SIZE,SZ)


	P_TYPE(1) = ACR$K_ID
	P_TYPE(2) = ACR$K_USER_DATA
	CALL COPY_PACKET_CLD (PKT,2,P_TYPE)

	SZ = PKT(2).DEF7.ACR$T_USER_DATA(1:1)
C
C	Another Undocumented (as far as I can tell) change to ACCOUNITNG format in V8.4
C	if the size is 255 then search for a null character and stop there.
C
	IF (SIZE .EQ. 255) THEN
		find_length: do size = 2, 32767
			if (PKT(2).DEF7.ACR$T_USER_DATA(size:size) .eq. char(0)) exit find_length
		end do find_length
	endif



C**********
	OFFSET = PKT(1).DEF2.ACR$W_USERNAME +1	! +1 to account for the overhead
						! of first byte in the packet
	IF (OFFSET .NE. 1) THEN
		FIELD_LEN = ICHAR(PKT(1).OVERLAY(OFFSET:OFFSET))
		USERNAME = PKT(1).OVERLAY(OFFSET+1:OFFSET+FIELD_LEN)
	ELSE
		USERNAME = ' '
	END IF

	report_it = 0
	if (username_filter_count .eq. 0) then
		report_it = 1
	else
		report_it = check_username(username,field_len)
	endif

	if (report_it .eq. 0) return


C**********
	OFFSET = PKT(1).DEF2.ACR$W_ACCOUNT +1	! +1 to account for the overhead
						! of first byte in the packet
	IF (OFFSET .NE. 1) THEN
		FIELD_LEN = ICHAR(PKT(1).OVERLAY(OFFSET:OFFSET))
		ACCOUNT = PKT(1).OVERLAY(OFFSET+1:OFFSET+FIELD_LEN)
	ELSE
		ACCOUNT = ' '
	END IF

	report_it = 0
	if (account_filter_count .eq. 0) then
		report_it = 1
	else
		report_it = check_account(account,field_len)
	endif

	if (report_it .eq. 0) return


	ISTATUS = LIB$FORMAT_DATE_TIME (
	1	tmp_time, MYACR.DEF1.ACR$Q_SYSTIME,date_context,,LIB$M_DATE_FIELDS)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	if (tmp_time .lt. since_time) return
	if (tmp_time .gt. before_time) return

	report_it = 0
	if (search_string_len .eq. 0) then
		report_it = 1
	else
		tmp_string = PKT(2).DEF7.ACR$T_USER_DATA(2:size+1)
		report_it = check_string(tmp_string)
	endif

	if (report_it .eq. 0) return

C*
C*	Get the date/time that the record was created
C*
!	CALL LIB$FORMAT_DATE_TIME(DATE_OUT,
!	1		MYACR.DEF1.ACR$Q_SYSTIME,,DATE_LEN)

	istatus = sys$asctim(date_len,date_out,MYACR.DEF1.ACR$Q_SYSTIME,)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	START_POS = 2
	END_POS = SIZE + 1
	IF (DO_PID) THEN
		IPID_SIZE = 9
	ELSE
		IPID_SIZE = 0
	ENDIF

	TEXT_OUT_LEN = SCREEN_WIDTH - DATE_LEN - 12 - 2 - IPID_SIZE - 1
C
C	DATE_LEN is length of date from above
C	12 characters for username 
c	2 is for the space before and after the username
C	IPID_SIZE is either 9 or 0 depending on if we are showing the PID
C

	IF (END_POS - START_POS .GT. TEXT_OUT_LEN) END_POS = TEXT_OUT_LEN + START_POS

C
	call do_heading()
		
	IF (DO_PID) THEN
		WRITE (6,601) DATE_OUT,USERNAME, PKT(1).DEF2.ACR$L_PID,PKT(2).DEF7.ACR$T_USER_DATA(START_POS:END_POS)
	ELSE
		WRITE (6,600) DATE_OUT,USERNAME, PKT(2).DEF7.ACR$T_USER_DATA(START_POS:END_POS)
	ENDIF
600	FORMAT (' ', A<DATE_LEN>,X,A12,X, A)
601	FORMAT (' ', A<DATE_LEN>,X,A12,X,Z8.8,X, A)
602	FORMAT (' ', A<DATE_LEN>,X,A12,10X, A)

	


	DO WHILE (END_POS .LT. SIZE + 1)

		START_POS = END_POS + 1
		END_POS = START_POS + TEXT_OUT_LEN
		IF (END_POS .GT. SIZE + 1) END_POS = SIZE + 1
		IF (DO_PID) THEN
			WRITE (6,602) ' ',' ', PKT(2).DEF7.ACR$T_USER_DATA(START_POS:END_POS)
		ELSE
			WRITE (6,600) ' ',' ', PKT(2).DEF7.ACR$T_USER_DATA(START_POS:END_POS)
		ENDIF

	ENDDO

	RETURN
	END


C*****************************************************************************

C*
C*	This routine accesses the ID and Image Packets of a record of
C*	type ACR$K_IMAGE.
C*

	SUBROUTINE RESOURCE_IMAGE_CLD
	IMPLICIT NONE
C*
	include 'USER_ACCOUNTNG_CLD.INC'
	INCLUDE '($LIBDTDEF)'

C******************************************************************************


	RECORD /PACKET/ PKT(3)

	INTEGER*2	P_TYPE(3)
	INTEGER*2	SIZE,START_POS,END_POS,TEXT_OUT_LEN
	CHARACTER*1	SZ
	CHARACTER*12	USERNAME,account
	CHARACTER*27	DATE_OUT
	CHARACTER*255	IMAGENAME
	CHARACTER*8	STATUS_STR


	INTEGER		FIELD_LEN,
     +			OFFSET
	INTEGER*4	DATE_LEN

	integer		report_it
	integer		check_username,check_account,check_string

	integer		istatus,sys$asctim

	INTEGER		IPID_SIZE

	integer		lib$format_date_time
	character*23	tmp_time
	character*255	tmp_string


	EQUIVALENCE (SIZE,SZ)

	P_TYPE(1) = ACR$K_ID
	P_TYPE(2) = ACR$K_RESOURCE
	P_TYPE(3) = ACR$K_IMAGENAME

	CALL COPY_PACKET_CLD (PKT,3,P_TYPE)

	SZ = PKT(3).DEF4.ACR$T_IMAGENAME(1:1)
	IF (SIZE .EQ. 255) THEN
		find_length: do size = 2, 32767
			if (PKT(3).DEF4.ACR$T_IMAGENAME(size:size) .eq. char(0)) exit find_length
		end do find_length
	endif



C**********
	OFFSET = PKT(1).DEF2.ACR$W_USERNAME +1	! +1 to account for the overhead
						! of first byte in the packet
	IF (OFFSET .NE. 1) THEN
		FIELD_LEN = ICHAR(PKT(1).OVERLAY(OFFSET:OFFSET))
		USERNAME = PKT(1).OVERLAY(OFFSET+1:OFFSET+FIELD_LEN)
	ELSE
		USERNAME = ' '
	END IF

	report_it = 0
	if (username_filter_count .eq. 0) then
		report_it = 1
	else
		report_it = check_username(username,field_len)
	endif

	if (report_it .eq. 0) return

C**********
	OFFSET = PKT(1).DEF2.ACR$W_ACCOUNT +1	! +1 to account for the overhead
						! of first byte in the packet
	IF (OFFSET .NE. 1) THEN
		FIELD_LEN = ICHAR(PKT(1).OVERLAY(OFFSET:OFFSET))
		ACCOUNT = PKT(1).OVERLAY(OFFSET+1:OFFSET+FIELD_LEN)
	ELSE
		ACCOUNT = ' '
	END IF

	report_it = 0
	if (account_filter_count .eq. 0) then
		report_it = 1
	else
		report_it = check_account(account,field_len)
	endif

	if (report_it .eq. 0) return

	ISTATUS = LIB$FORMAT_DATE_TIME (
	1	tmp_time, MYACR.DEF1.ACR$Q_SYSTIME,date_context,,LIB$M_DATE_FIELDS)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	if (tmp_time .lt. since_time) return
	if (tmp_time .gt. before_time) return

	report_it = 0
	if (search_string_len .eq. 0) then
		report_it = 1
	else
		tmp_string = PKT(3).DEF4.ACR$T_IMAGENAME(2:SIZE+1)
		report_it = check_string(tmp_string)
	endif

	if (report_it .eq. 0) return

C*
C*	Get the date/time that the record was created
C*
	istatus = sys$asctim(date_len,date_out,MYACR.DEF1.ACR$Q_SYSTIME,)
	IF (.NOT. ISTATUS) CALL LIB$STOP (%VAL(ISTATUS))

	start_pos = 2
	end_pos = size + 1

	IF (DO_PID) THEN
		IPID_SIZE = 9
	ELSE
		IPID_SIZE = 0
	ENDIF

	TEXT_OUT_LEN = SCREEN_WIDTH - DATE_LEN - 12 - 2 - 7 - IPID_SIZE - 2 - 8

	IF (END_POS - START_POS .GT. TEXT_OUT_LEN) END_POS = TEXT_OUT_LEN + START_POS

C
C	Copy the IMAGENAME into a temp field so we can left justify it
C
	if (size .gt. 254) size = 254
	WRITE (IMAGENAME,'(A<SIZE>)') PKT(3).DEF4.ACR$T_IMAGENAME(2:SIZE+1)
C
C	Copy the istatus into a temp string, blank out OK istatus strings
C
	WRITE (STATUS_STR,'(Z8.8)') PKT(2).DEF3.ACR$L_STATUS
	IF (STATUS_STR .EQ. '00000001') STATUS_STR = ' ' ! %SYSTEM-S-NORMAL, normal successful completion
	IF (STATUS_STR .EQ. '10000001') STATUS_STR = ' ' ! %SYSTEM-S-NORMAL, normal successful completion, no display
	IF (IMAGENAME .EQ. 'DSA0:[SYS0.SYSCOMMON.][SYSEXE]LOGINOUT.EXE'
	1	.AND. STATUS_STR .EQ. '00000000') STATUS_STR = ' ' ! %NONAME-W-NOMSG, Message number 00000000

	call do_heading()

	IF (DO_PID) THEN
		WRITE (6,601) DATE_OUT,USERNAME,PKT(1).DEF2.ACR$L_PID, IMAGENAME(1:text_out_len),STATUS_STR
	ELSE
		WRITE (6,600) DATE_OUT,USERNAME,IMAGENAME(1:text_out_len),STATUS_STR
	ENDIF
600	FORMAT (' ', A<DATE_LEN>,X,A12,X,'Image: ', A<text_out_len>, 2X, A8)
601	FORMAT (' ', A<DATE_LEN>,X,A12,X,Z8.8,X,'Image: ', A<text_out_len>, 2X, A8)
602	FORMAT (' ', A<DATE_LEN>,X,A12,9X,'Image: ', A<text_out_len>, 2X, A8)

C
C	Remove "Image: " from the output so the text_out_len is 7 bytes wider
C
	text_out_len = text_out_len + 7

	do while (end_pos .lt. size + 1)
		START_POS = END_POS + 1
		END_POS = START_POS + TEXT_OUT_LEN
		IF (END_POS .GT. SIZE + 1) END_POS = SIZE + 1

		IF (DO_PID) THEN
			WRITE (6,604) ' ',' ', IMAGENAME(START_POS:END_POS)
		ELSE
			WRITE (6,603) ' ',' ', IMAGENAME(START_POS:END_POS)
		ENDIF
	end do

603	FORMAT (' ', A<DATE_LEN>,X,A12,X,A)
604	FORMAT (' ', A<DATE_LEN>,X,A12,10X,A)
	RETURN
	END


C*****************************************************************************

C*
C*	This routine makes copies of packets for easier access by
C*	the program. The reason we make a copy of each packet is
C*	that mose packets are variable length; this makes it
C*	impossible to define an accounting record in a simple
C*	structure statement.
C*

	SUBROUTINE COPY_PACKET_CLD (PKT, N, P_TYPE)

	implicit none

	integer	i,n
C*
	include 'USER_ACCOUNTNG_CLD.INC'

C******************************************************************************

	RECORD /PACKET/ PKT(N)

	CHARACTER*2	PACKET_SIZE_OFF
	INTEGER*2	SIZE,
	1		PACKET_SIZE,
	2		P_TYPE(N),
	3		PACKET_TYPE

	EQUIVALENCE	(PACKET_SIZE_OFF, PACKET_SIZE)

	SIZE = 13	! Location of the first packet size field

C*
C*	This routine calculates the size of each packet and copies that
C*	packet to a packet record.
C*
	DO I = 1, N

		PACKET_SIZE_OFF = MYACR.ACR_STRING (SIZE+2:SIZE+3)
		PKT(I).PACKET_STRING(1:PACKET_SIZE) = MYACR.ACR_STRING(SIZE:SIZE+PACKET_SIZE-1)
		SIZE = SIZE + PACKET_SIZE

		CALL MVBITS (PKT(I).DEF.ACR$W_TYPE,1,7,PACKET_TYPE,0)
		IF (P_TYPE(I) .NE. PACKET_TYPE) THEN
			TYPE *, 'Bad Packet Type ', PACKET_TYPE
		ENDIF
	ENDDO

	RETURN
	END


	integer function  check_username(username,username_len)
	implicit none

C*
	include 'USER_ACCOUNTNG_CLD.INC'
	integer		i,str$match_wild,str$upcase,istatus
	external	str$_match

	integer		username_len
	character*(*)	username

	istatus = str$upcase(username,username)
	if (.not. istatus) call lib$stop(%val(istatus))

	check_username = 0

	do i=1, username_filter_count
		istatus = str$match_wild(username(1:username_len), username_filter(I)(1:username_filter_len(i)))
		if (istatus .eq. %loc(str$_match)) check_username = 1
	enddo

	end



	integer function  check_account(account,account_len)
	implicit none

C*
	include 'USER_ACCOUNTNG_CLD.INC'
	integer		i,str$match_wild,str$upcase,istatus
	external	str$_match

	integer		account_len
	character*(*)	account

	istatus = str$upcase(account,account)
	if (.not. istatus) call lib$stop(%val(istatus))

	check_account = 0

	do i=1, account_filter_count
		istatus = str$match_wild(account(1:account_len),account_filter(i)(1:account_filter_len(i)))
		if (istatus .eq. %loc(str$_match)) check_account = 1
	enddo

	end

	integer function  check_string(string)
	implicit none

C*
	include 'USER_ACCOUNTNG_CLD.INC'
	integer		i,str$match_wild,str$upcase,istatus
	external	str$_match

	character*(*)	string

	istatus = str$upcase(string,string)
	if (.not. istatus) call lib$stop(%val(istatus))

	check_string = 0

	istatus = str$match_wild(string,search_string(1:search_string_len))
	if (istatus .eq. %loc(str$_match)) check_string = 1
 
	end
