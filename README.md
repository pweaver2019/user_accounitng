# User Accounting

This utility displays user entries in accounting files in a better format than the standard accounting command.

## Description

The utility can be passed a single accounting data file or a wildcard that returns multiple files. The user can pass a string of characters to search for, specify a starting and ending date/time, specify a specific username and ask for image records to be included or not.

Also includes a program that will send user messages to the accounting file, useful for tracking the progress of long running batch jobs.

The third program presents a menu of available date formats on systems that have executed "SYS$STARTUP:LIB$DT_STARTUP" in SYSTATUP_VMS.COM.

## Usage

The basic syntax is

    $ USER_ACCOUNTING [accounting_data_file] [/START=datetime] [/BEFORE=datetime] [/SEARCH=searchstring] [/USERNAME=username] [/OUTFILE=filename] [/ACCOUNT=useraccount] [/PID] [/LOG] [/STAT]

Here are some examples of USER_ACCOUNTING.

    $ SET COMMAND USER_ACCOUNTING_CLD
    $ USER_ACCOUNTING   ! Dumps all user records in SYS$MANAGER:ACCOUNTNG.DAT
    $ USER_ACCOUNTING /IMAGE ! Dumps all user and image records in SYS$MANAGER:ACCOUNTING.DAT
    $ USER_ACCOUNTING /SEARCH=PUBLICKEY DSA300:[ACCOUNTING_ARCHIVE]*20250*.DAT /LOG ! Searches a group of files, logging each name as it opens it
    $ USER_ACCOUNTING /SEARCH=TELNETSYM/PID/STAT/IMAGE ! Search for telnetsym in image records show the PID and a statistic line at the end

Here are some examples of DCL_ACCOUNTING_MSG.

    $ DCL_ACCOUNTING_MSG:==$[]DCL_ACCOUNTING_MSG
    $ SET PROCESS/PARSE=EXTENDED ! with extended parsing case is preserved
    $ DCL_ACCOUNTING_MSG Backup of disk 'target starting
    $ ...
    $ DCL_ACCOUNTING_MSG Backup of disk 'target done status: 'SAV_STATUS
    $ SET PROCESS/PARSE=TRADITIONAL ! with traditional parsing the text is set to upper case unless quotes are used
    $ DCL_ACCOUNTING_MSG "Backup of disk ''target' starting"
    $ ...
    $ DCL_ACCOUNTING_MSG "Backup of disk ''target' done status: ''SAV_STATUS'"

Here is what select_date_time_formats.for shows. Use the Up and Down arrows to make a selection, then press enter to go to the time formats.

        ┌──────────────Select the date format──────────────┐
        │                                                  │
        │ !DB-!MAAU-!Y4 =  1-DEC-2026                      │
        │ !DB !MAU !Y4 =  1 DECEMBER 2026                  │
        │ !DB.!MAU !Y4 =  1.DECEMBER 2026                  │
        │ !DB.!MAU.!Y4 =  1.DECEMBER.2026                  │
        │ !DB !MAU !Y2 =  1 DECEMBER 26                    │
        │ !DB !MAAU !Y2 =  1 DEC 26                        │
        │ !DB.!MAAU !Y2 =  1.DEC 26                        │
        │ !DB.!MAAU.!Y2 =  1.DEC.26                        │
        │ !DB !MAAU !Y4 =  1 DEC 2026                      │
        │ !DB.!MAAU !Y4 =  1.DEC 2026                      │
        │ !DB.!MAAU.!Y4 =  1.DEC.2026                      │
        │ !MAU !DD, !Y4 = DECEMBER 1, 2026                 │
        │ !MN0/!D0/!Y2 = 12/01/26                          │
        │ !MN0-!D0-!Y2 = 12-01-26                          │
        │ !MN0.!D0.!Y2 = 12.01.26                          │
        │ !MN0 !D0 !Y2 = 12 01 26                          │
        │ !D0/!MN0/!Y2 = 01/12/26                          │
        │ !D0/!MN0-!Y2 = 01/12-26                          │
        │ !D0-!MN0-!Y2 = 01-12-26                          │
        └──────────────────────────────────────────────────┘

## Note for older versions of VMS

Older versions of VMS did not have Accessed, Attributes or Update_data in the Common File Qualifier Routines. When building USER_ACCOUNTING_CLD on an older version these lines will need to be removed from the .CLD file. Really old VAX versions did not have the Common File Qualifier Routines, both the .CLD and .FOR will need to be modified for those systems.

