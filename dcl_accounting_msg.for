
C
C	06-MAR-2015	PRW	Original
C
C	This can be used to send a message to the accounting file
C	for example
C
C	If you have SET PROCESS/PARSE=TRADITIONAL then you must put lower case
C	messages in quotes, if you have SET PROCESS/PARSE=EXTENDED then the
C	case will be preserved without needing quotes
C
C	$ SET PROCESS/PARSE=EXTENDED
C	$ DCL_ACCOUNTING_MSG:==$[]DCL_ACCOUNTING_MSG
C	$ DCL_ACCOUNTING_MSG Backup of disk 'target starting
C	$ ...
C	$ DCL_ACCOUNTING_MSG Backup of disk 'target done status: 'SAV_STATUS
C
C       $ SET PROCESS/PARSE=TRADITIONAL
C       $ DCL_ACCOUNTING_MSG:==$[]DCL_ACCOUNTING_MSG
C       $ DCL_ACCOUNTING_MSG "Backup of disk ''target' starting"
C       $ ...
C       $ DCL_ACCOUNTING_MSG "Backup of disk ''target' done status: ''SAV_STATUS'"
C


	INTEGER*4	LIB$GET_FOREIGN,RLENGTH, STATUS
	CHARACTER*255	INLINE



	STATUS = LIB$GET_FOREIGN (INLINE,'Enter Message: ',RLENGTH,)

	IF (.NOT. STATUS) CALL LIB$STOP (%VAL(STATUS))

	IF (RLENGTH .GT. 255) THEN
		TYPE *, 'String too long, use < 255 characters'
		CALL LIB$STOP (%VAL(4))
	ENDIF

	CALL SEND_MESSAGE_ACCOUNTING(INLINE(1:RLENGTH))

	END

