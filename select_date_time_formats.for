!
!	Dumps out all the date and time formats defined in the LNM$DT_FORMAT_TABLE
!	table. You select a data and a time format and after exiting
!	the logical LIB$DT_FORMAT will be defined in your process table.
!
!	You can view the formats using SHOW LOG/TABLE=LNM$DT_FORMAT_TABLE
!
!	If the table is empty, or nearly empty then you should uncomment
!		@SYS$STARTUP:LIB$DT_STARTUP
!	in SYS$MANAGER:SYSTARTUP_VMS.COM
!
!	Peter Weaver 9-DEC-2025
!
	options/extend_source
	implicit none

	include '($libdef)'
	INCLUDE '($LIBDTDEF)'
	include '($ssdef)'
	include '($lnmdef)'
	include '($smgdef)'


	integer*4	status
	integer*4	logical_number, date_context,outstr_len
	integer*4	curr_format_len, curr_format2_len
	integer*4	p_id, k_id, d_id, d_id2
	integer*4	date_selected, time_selected
	character*128	languages(100),curr_language,outstr
	character*128	curr_format,curr_format2
	character*128	date_example(999),time_example(999)
	character*19	curr_logname,format_selected(2)

	integer*4	LIB$GET_LOGICAL,LIB$SET_LOGICAL,LIB$GET_USERS_LANGUAGE
	integer*4	LIB$FORMAT_DATE_TIME,sys$trnlnm,LIB$INIT_DATE_TIME_CONTEXT
	integer*4	smg$create_pasteboard, smg$create_virtual_keyboard
	integer*4	smg$create_virtual_display, smg$paste_virtual_display
	integer*4	smg$create_menu, smg$select_from_menu, smg$delete_menu
	integer*4	smg$delete_virtual_keyboard,smg$delete_pasteboard,smg$delete_virtual_display
	integer*4	SMG$LABEL_BORDER
	external	LIB$GET_LOGICAL,LIB$SET_LOGICAL,LIB$GET_USERS_LANGUAGE
	external	LIB$FORMAT_DATE_TIME,sys$trnlnm,LIB$INIT_DATE_TIME_CONTEXT
	external	smg$create_pasteboard, smg$create_virtual_keyboard
	external	smg$create_virtual_display, smg$paste_virtual_display
	external	smg$create_menu, smg$select_from_menu, smg$delete_menu
	external	smg$delete_virtual_keyboard,smg$delete_pasteboard,smg$delete_virtual_display
	external	SMG$LABEL_BORDER

	structure	/item_descriptor/
		integer*2	buf_len
		integer*2	item_code
		integer*4	buf_addr
		integer*4	ret_len_addr
	end structure

	record /item_descriptor/item_list(2)
	record /item_descriptor/logical_values(3)

	status = lib$get_users_language(curr_language)
	if (status .eq. lib$_ENGLUSED) then
		type *, 'No Language set, defaulting to English'
		curr_language = 'ENGLISH'
	else
		if (.not. status) call lib$signal(%val(status))
		type *, 'Language is set to ',curr_language(1:25)
	endif


!	When walking through LIB$DATE_FORMAT_xyz or LIB$TIME_FORMAT_xyz, 
!	the xyz can have the value 001 through 999, with 001 to 500 reserved
!	and 501 through 999 open for users to define

        logical_number = 0

	item_list(1).item_code = LNM$_STRING
	item_list(1).buf_addr = %loc(curr_format)
	item_list(1).buf_len = 255
	item_list(1).ret_len_addr = %loc(curr_format_len)
	item_list(2).item_code = 0


D	type *, 'These are the Date Formats defined on the system.'

	status = smg$create_pasteboard(p_id)
	if (.not. status) call lib$signal(%val(status))
	status = smg$create_virtual_keyboard(k_id)
	if (.not. status) call lib$signal(%val(status))
	status = smg$create_virtual_display(20,50,d_id, smg$m_border)
	if (.not. status) call lib$signal(%val(status))
	status = SMG$LABEL_BORDER(d_id,'Select the date format')
	if (.not. status) call lib$signal(%val(status))
	status = smg$create_virtual_display(20,50,d_id2, smg$m_border)
	if (.not. status) call lib$signal(%val(status))
	status = SMG$LABEL_BORDER(d_id2,'Select the time format')
	if (.not. status) call lib$signal(%val(status))

	status = smg$paste_virtual_display(d_id,p_id,2,2)
	if (.not. status) call lib$signal(%val(status))


	do logical_number = 1, 999
		write(curr_logname,'(A,I3.3)') 'LIB$DATE_FORMAT_',logical_number
		status = sys$trnlnm(LNM$M_CASE_BLIND,'LNM$DT_FORMAT_TABLE',
	1		curr_logname(1:19),,item_list)
		curr_format2 = '|'//curr_format(1:curr_format_len)//'| !H04:!M0:!S0.!C2 |'
		curr_format2_len = curr_format_len + 21
		if (status .eq. ss$_NORMAL) then
			status = LIB$INIT_DATE_TIME_CONTEXT(DATE_CONTEXT,LIB$K_OUTPUT_FORMAT,curr_format2(1:curr_format2_len))
			if (.not. status) call lib$signal(%val(status))

			status = lib$format_date_time(outstr,,date_context,outstr_len,LIB$M_DATE_FIELDS)
			if (.not. status) call lib$signal(%val(status))
D			type *, 'Date Format', logical_number, ' ',curr_format(1:curr_format_len), '=', outstr(1:outstr_len)
			date_example(logical_number) = curr_format(1:curr_format_len) // ' = ' // outstr(1:outstr_len)
		endif
	end do

	status = smg$create_menu(d_id,date_example,smg$k_vertical,,2,)
	if (.not. status) call lib$signal(%val(status))

	status = smg$select_from_menu(k_id, d_id, date_selected,1,smg$m_return_immed,,,,,smg$m_bold,0)
	if (.not. status) call lib$signal(%val(status))




D	type *, 'These are the time formats defined on the system.'

	do logical_number = 1, 999
		write(curr_logname,'(A,I3.3)') 'LIB$TIME_FORMAT_',logical_number
		status = sys$trnlnm(LNM$M_CASE_BLIND,'LNM$DT_FORMAT_TABLE',
	1		curr_logname(1:19),,item_list)
		curr_format2 = '| !DB-!MAAU-!Y4 |'//curr_format(1:curr_format_len)//'|'
		curr_format2_len = curr_format_len + 18
		if (status .eq. ss$_NORMAL) then
			status = LIB$INIT_DATE_TIME_CONTEXT(DATE_CONTEXT,LIB$K_OUTPUT_FORMAT,curr_format2(1:curr_format2_len))
			if (.not. status) call lib$signal(%val(status))

			status = lib$format_date_time(outstr,,date_context,outstr_len,LIB$M_TIME_FIELDS)
			if (.not. status) call lib$signal(%val(status))
D			type *, 'Time Format', logical_number, ' ',curr_format(1:curr_format_len), '=', outstr(1:outstr_len)
			time_example(logical_number) = curr_format(1:curr_format_len) // ' = ' // outstr(1:outstr_len)
		endif
	end do

	status = smg$delete_menu(d_id,smg$m_erase_menu)
	if (.not. status) call lib$signal(%val(status))

	status = smg$paste_virtual_display(d_id2,p_id,2,2)
	if (.not. status) call lib$signal(%val(status))

	status = smg$create_menu(d_id2,time_example,smg$k_vertical,,2,)
	if (.not. status) call lib$signal(%val(status))

	status = smg$select_from_menu(k_id, d_id2, time_selected, 1,smg$m_return_immed,,,,,smg$m_bold,0)
	if (.not. status) call lib$signal(%val(status))

	status = smg$delete_menu(d_id2,smg$m_erase_menu)
	if (.not. status) call lib$signal(%val(status))

C
C	Cleanup the keyboard, pasteboard and display
C
        status = smg$delete_virtual_keyboard(k_id)
	if (.not. status) call lib$signal(%val(status))

        status = smg$delete_pasteboard(p_id,SMG$M_ERASE_PBD)
	if (.not. status) call lib$signal(%val(status))

        status = smg$delete_virtual_display(d_id)
	if (.not. status) call lib$signal(%val(status))

        status = smg$delete_virtual_display(d_id2)
	if (.not. status) call lib$signal(%val(status))


	write(format_selected(1),'(A,I3.3)') 'LIB$DATE_FORMAT_',date_selected
	write(format_selected(2),'(A,I3.3)') 'LIB$TIME_FORMAT_',time_selected
	logical_values(1).item_code = LNM$_STRING
	logical_values(1).buf_addr = %loc(format_selected(1))
	logical_values(1).buf_len = len(format_selected(1))
	logical_values(1).ret_len_addr = 0
	logical_values(2).item_code = LNM$_STRING
	logical_values(2).buf_addr = %loc(format_selected(2))
	logical_values(2).buf_len = len(format_selected(2))
	logical_values(2).ret_len_addr = 0
	logical_values(3).item_code = 0

	status = lib$set_logical('LIB$DT_FORMAT',,'LNM$PROCESS',,logical_values)
	if (.not. status) call lib$signal(%val(status))


	end

!		Language is set to ENGLISH                  
!		These are the Date Formats defined on the system.
!		Date Format           1  !DB-!MAAU-!Y4= 9-DEC-2025
!		Date Format           2  !DB !MAU !Y4= 9 DECEMBER 2025
!		Date Format           3  !DB.!MAU !Y4= 9.DECEMBER 2025
!		Date Format           4  !DB.!MAU.!Y4= 9.DECEMBER.2025
!		Date Format           5  !DB !MAU !Y2= 9 DECEMBER 25
!		Date Format           6  !DB !MAAU !Y2= 9 DEC 25
!		Date Format           7  !DB.!MAAU !Y2= 9.DEC 25
!		Date Format           8  !DB.!MAAU.!Y2= 9.DEC.25
!		Date Format           9  !DB !MAAU !Y4= 9 DEC 2025
!		Date Format          10  !DB.!MAAU !Y4= 9.DEC 2025
!		Date Format          11  !DB.!MAAU.!Y4= 9.DEC.2025
!		Date Format          12  !MAU !DD, !Y4=DECEMBER 9, 2025
!		Date Format          13  !MN0/!D0/!Y2=12/09/25
!		Date Format          14  !MN0-!D0-!Y2=12-09-25
!		Date Format          15  !MN0.!D0.!Y2=12.09.25
!		Date Format          16  !MN0 !D0 !Y2=12 09 25
!		Date Format          17  !D0/!MN0/!Y2=09/12/25
!		Date Format          18  !D0/!MN0-!Y2=09/12-25
!		Date Format          19  !D0-!MN0-!Y2=09-12-25
!		Date Format          20  !D0.!MN0.!Y2=09.12.25
!		Date Format          21  !D0 !MN0 !Y2=09 12 25
!		Date Format          22  !Y2/!MN0/!D0=25/12/09
!		Date Format          23  !Y2-!MN0-!D0=25-12-09
!		Date Format          24  !Y2.!MN0.!D0=25.12.09
!		Date Format          25  !Y2 !MN0 !D0=25 12 09
!		Date Format          26  !Y2!MN0!D0=251209
!		Date Format          27  /!Y2.!MN0.!D0=/25.12.09
!		Date Format          28  !MN0/!D0/!Y4=12/09/2025
!		Date Format          29  !MN0-!D0-!Y4=12-09-2025
!		Date Format          30  !MN0.!D0.!Y4=12.09.2025
!		Date Format          31  !MN0 !D0 !Y4=12 09 2025
!		Date Format          32  !D0/!MN0/!Y4=09/12/2025
!		Date Format          33  !D0-!MN0-!Y4=09-12-2025
!		Date Format          34  !D0.!MN0.!Y4=09.12.2025
!		Date Format          35  !D0 !MN0 !Y4=09 12 2025
!		Date Format          36  !Y4/!MN0/!D0=2025/12/09
!		Date Format          37  !Y4-!MN0-!D0=2025-12-09
!		Date Format          38  !Y4.!MN0.!D0=2025.12.09
!		Date Format          39  !Y4 !MN0 !D0=2025 12 09
!		Date Format          40  !Y4!MN0!D0=20251209
!		Date Format          41  !Y4-!MAU-!DD=2025-DECEMBER-9
!		Date Format          42  !Y4年!MNB月!DB日 !WAU =2025年12月 9日 TUE 
!		Date Format          43  !Y4年!MNB月!DB日 !WU =2025年12月 9日 TUESDAY 
!		Date Format          44  !Y4取!MNB盘!DB攀 !WAU =2025取12盘 9攀 TUE 
!		Date Format          45  !Y4取!MNB盘!DB攀 !WU =2025取12盘 9攀 TUESDAY 
!		Date Format          46  !Y4 斥 !MNB 岿 !DB 老 !WAU =2025 斥 12 岿  9 老 TUE 
!		Date Format          47  !Y4 斥 !MNB 岿 !DB 老 !WU = 2025 斥 12 岿  9 老 TUESDAY 
!		Date Format         501  !MAAC !DB, !Y2=Dec  9, 25
!		Date Format         502  !WC, !MAC !DD, !Y4=Tuesday, December 9, 2025
!		These are the time formats defined on the system.
!		Time Format           1  !H04:!M0:!S0.!C2=14:29:27.50
!		Time Format           2  !H04:!M0:!S0=14:29:27
!		Time Format           3  !H04.!M0.!S0=14.29.27
!		Time Format           4  !H04 !M0 !S0=14 29 27
!		Time Format           5  !H04:!M0=14:29
!		Time Format           6  !H04.!M0=14.29
!		Time Format           7  !H04 !M0=14 29
!		Time Format           8  !HH4:!M0=14:29
!		Time Format           9  !HH4.!M0=14.29
!		Time Format          10  !HH4 !M0=14 29
!		Time Format          11  !H02:!M0 !MIU=02:29 PM
!		Time Format          12  !HH2:!M0 !MIU=2:29 PM
!		Time Format          13  !H04!M0=1429
!		Time Format          14  !H04H!M0m=14H29m
!		Time Format          15  kl !H04.!M0=kl 14.29
!		Time Format          16  !H04H!M0'=14H29'
!		Time Format          17  !H04.!M0 h=14.29 h
!		Time Format          18  h !H04.!M0=h 14.29
!		Time Format          19  !HH4 h !MM=14 h 29
!		Time Format          20  !HH4 h !MM min !SS s=14 h 29 min 27 s
!		Time Format          21  !MIU!HB2时!MB分!SB秒=PM 2时29分27秒
!		Time Format          22  !MIU!HB2针!MB拧!SB茵=PM 2针29拧27茵
!		Time Format          23  !MIU !HB2 矫 !MB 盒 !SB 檬=PM  2 矫 29 盒 27 檬
!		Time Format         501  !HB2:!M0 !MIL= 2:29 pm
!		
