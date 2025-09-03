        IDENTIFICATION DIVISION.
       PROGRAM-ID. INQHIST.
      *****************************************************************
      * Transaction History Inquiry Handler                             *
      * - Retrieves transaction history from DB2                       *
      * - Formats history data for display                            *
      * - Supports scrolling through history                          *
      *****************************************************************
       
       ENVIRONMENT DIVISION.
      * ENVIRONMENT DIVISION: System and file configuration
      * Similar to configuration files or environment setup in modern applications
       
       DATA DIVISION.
      * DATA DIVISION: All variable and data structure declarations
      * Similar to class properties or struct definitions in modern languages
       WORKING-STORAGE SECTION.
      * WORKING-STORAGE: Local variables that persist during program execution
      * Like instance variables in OOP or static variables in functions
       01  WS-COMMAREA.
           COPY INQCOM.
           
       01  WS-DB2-AREA.
      * EXEC SQL: Embedded SQL statements for database operations
      * Similar to SQL queries in modern database frameworks
           EXEC SQL INCLUDE SQLCA END-EXEC.
           
       01  WS-HISTORY-TABLE.
           05 WS-HISTORY-ENTRY OCCURS 10 TIMES.
              10 WS-TRANS-DATE    PIC X(10).
              10 WS-TRANS-TYPE    PIC X(4).
      * COMP-3: Packed decimal format for efficient numeric storage
      * Similar to decimal types in modern languages for financial data
              10 WS-TRANS-UNITS   PIC S9(9)V99 COMP-3.
              10 WS-TRANS-PRICE   PIC S9(9)V99 COMP-3.
              10 WS-TRANS-AMOUNT  PIC S9(9)V99 COMP-3.
              
       01  WS-FLAGS.
      * COMP: Binary storage format for efficient numeric processing
      * Similar to native integer types in modern languages
           05 WS-RESPONSE-CODE    PIC S9(8) COMP.
           05 WS-MORE-HISTORY     PIC X VALUE 'N'.
      * 88-level condition names work like boolean constants or enums
      * Providing readable condition checking in modern language style
              88 MORE-ROWS             VALUE 'Y'.
              88 NO-MORE-ROWS          VALUE 'N'.
      * COMP: Binary storage for efficient processing
           05 WS-ROW-COUNT        PIC S9(4) COMP.
           
       01  WS-DB2-REQUEST.
           05 DB2-REQUEST-TYPE        PIC X.
      * COMP: Binary format for response codes
           05 DB2-RESPONSE-CODE       PIC S9(8) COMP.
           05 DB2-CONNECTION-TOKEN    PIC X(16).
           05 DB2-ERROR-INFO.
      * COMP: Binary storage for SQL return codes
              10 DB2-SQLCODE          PIC S9(9) COMP.
              10 DB2-ERROR-MSG        PIC X(80).
           
       01  WS-CURSOR-REQUEST.
           05 CURS-REQUEST-TYPE     PIC X.
           05 CURS-NAME             PIC X(18) VALUE 'HISTORY_CURSOR'.
           05 CURS-STMT             PIC X(240).
           05 CURS-ARRAY-FETCH      PIC X VALUE 'Y'.
      * COMP: Binary format for cursor operation response codes
           05 CURS-RESPONSE-CODE    PIC S9(8) COMP.
           05 CURS-DATA-AREA        PIC X(3000).
      * COMP: Binary storage for data length values
           05 CURS-DATA-LENGTH      PIC S9(4) COMP.
           
       01  WS-RECOVERY-REQUEST.
           05 RECV-REQUEST-TYPE     PIC X.
      * COMP: Binary format for recovery response codes
           05 RECV-RESPONSE-CODE    PIC S9(8) COMP.
      * COMP: Binary storage for SQL error codes
           05 RECV-SQLCODE          PIC S9(9) COMP.
           05 RECV-ERROR-INFO.
              10 RECV-PROGRAM       PIC X(8).
              10 RECV-CURSOR        PIC X(18).
              10 RECV-MESSAGE       PIC X(80).
           05 RECV-STATUS           PIC X.
      * 88-level condition names work like boolean constants or enums
      * Providing readable condition checking in modern language style
              88 RECV-SUCCESS            VALUE 'S'.
              88 RECV-FAILED            VALUE 'F'.
              88 RECV-RETRY             VALUE 'R'.
           
       LINKAGE SECTION.
       01  DFHCOMMAREA.
           COPY INQCOM.
           
       PROCEDURE DIVISION.
      * PROCEDURE DIVISION: Executable code section
      * Similar to methods, functions, or main execution blocks in modern languages
      * PERFORM statements are like function calls or subroutine invocations in modern languages
           PERFORM P100-INIT-PROGRAM
              THRU P100-EXIT.
              
           PERFORM P200-GET-HISTORY
              THRU P200-EXIT.
              
           PERFORM P300-FORMAT-DISPLAY
              THRU P300-EXIT.
              
      * EXEC CICS: Embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications
           EXEC CICS RETURN END-EXEC.
           
       P100-INIT-PROGRAM.
           MOVE DFHCOMMAREA TO WS-COMMAREA.
           MOVE ZEROS TO WS-ROW-COUNT.
           SET NO-MORE-ROWS TO TRUE.
           
      * EXEC CICS: Set up error handling for CICS operations
      * Similar to try-catch blocks or error handlers in modern applications
           EXEC CICS HANDLE CONDITION
                     ERROR(P999-ERROR-ROUTINE)
           END-EXEC.
           
      * PERFORM: Function call to database connection routine
           PERFORM P150-DB2-CONNECT
              THRU P150-EXIT.
       P100-EXIT.
           EXIT.
           
       P150-DB2-CONNECT.
           MOVE 'C' TO DB2-REQUEST-TYPE.
           
      * EXEC CICS LINK: Call another CICS program (like microservice call)
      * Similar to calling external services or APIs in modern applications
           EXEC CICS LINK PROGRAM('DB2ONLN')
                     COMMAREA(WS-DB2-REQUEST)
                     LENGTH(LENGTH OF WS-DB2-REQUEST)
           END-EXEC.
           
           IF DB2-RESPONSE-CODE NOT = 0
              MOVE 'C' TO RECV-REQUEST-TYPE
              MOVE 'INQHIST' TO RECV-PROGRAM
              MOVE DB2-SQLCODE TO RECV-SQLCODE
              
      * EXEC CICS LINK: Call database recovery program
      * Similar to calling error recovery services in modern applications
              EXEC CICS LINK PROGRAM('DB2RECV')
                        COMMAREA(WS-RECOVERY-REQUEST)
                        LENGTH(LENGTH OF WS-RECOVERY-REQUEST)
              END-EXEC
              
              IF RECV-SUCCESS
      * PERFORM: Retry database connection (like calling a retry function)
                 PERFORM P150-DB2-CONNECT
                    THRU P150-EXIT
              ELSE
                 MOVE RECV-MESSAGE 
                   TO INQCOM-ERROR-MSG OF WS-COMMAREA
      * PERFORM: Call error handling routine (like exception handling)
                 PERFORM P999-ERROR-ROUTINE
                    THRU P999-EXIT
              END-IF
           END-IF.
           
           MOVE DB2-CONNECTION-TOKEN 
             TO WS-DB2-TOKEN.
       P150-EXIT.
           EXIT.
           
       P200-GET-HISTORY.
           MOVE 'SELECT TRANS_DATE, TRANS_TYPE, TRANS_UNITS, ' &
                'TRANS_PRICE, TRANS_AMOUNT ' &
                'FROM POSHIST ' &
                'WHERE ACCOUNT_NO = ? ' &
                'ORDER BY TRANS_DATE DESC' 
             TO CURS-STMT.
             
           MOVE 'D' TO CURS-REQUEST-TYPE.
      * EXEC CICS LINK: Define database cursor for query execution
      * Similar to preparing database statements in modern applications
           EXEC CICS LINK PROGRAM('CURSMGR')
                     COMMAREA(WS-CURSOR-REQUEST)
                     LENGTH(LENGTH OF WS-CURSOR-REQUEST)
           END-EXEC.
           
           IF CURS-RESPONSE-CODE = 0
              MOVE 'O' TO CURS-REQUEST-TYPE
      * EXEC CICS LINK: Open database cursor for data retrieval
      * Similar to opening database connections or result sets in modern apps
              EXEC CICS LINK PROGRAM('CURSMGR')
                        COMMAREA(WS-CURSOR-REQUEST)
                        LENGTH(LENGTH OF WS-CURSOR-REQUEST)
              END-EXEC
              
              IF CURS-RESPONSE-CODE = 0
      * PERFORM: Call data fetching routine (like calling a data access method)
                 PERFORM P250-FETCH-HISTORY
                    THRU P250-EXIT
              END-IF
           END-IF.
           
           MOVE 'C' TO CURS-REQUEST-TYPE.
      * EXEC CICS LINK: Close database cursor after processing
      * Similar to closing database connections or cleaning up resources
           EXEC CICS LINK PROGRAM('CURSMGR')
                     COMMAREA(WS-CURSOR-REQUEST)
                     LENGTH(LENGTH OF WS-CURSOR-REQUEST)
           END-EXEC.
       P200-EXIT.
           EXIT.
           
       P250-FETCH-HISTORY.
           MOVE 'F' TO CURS-REQUEST-TYPE.
      * EXEC CICS LINK: Fetch data from database cursor
      * Similar to reading data from database result sets in modern applications
           EXEC CICS LINK PROGRAM('CURSMGR')
                     COMMAREA(WS-CURSOR-REQUEST)
                     LENGTH(LENGTH OF WS-CURSOR-REQUEST)
           END-EXEC.
           
           IF CURS-RESPONSE-CODE >= 0
              MOVE CURS-DATA-AREA TO WS-HISTORY-TABLE
           END-IF.
       P250-EXIT.
           EXIT.
           
       P300-FORMAT-DISPLAY.
      * EXEC CICS SEND MAP: Display formatted screen to user
      * Similar to rendering web pages or UI screens in modern applications
           EXEC CICS SEND MAP('HISMAP')
                     MAPSET('INQSET')
                     FROM(WS-HISTORY-TABLE)
                     LENGTH(LENGTH OF WS-HISTORY-TABLE)
                     ERASE
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
       P300-EXIT.
           EXIT.
           
       P999-ERROR-ROUTINE.
           MOVE SQLCODE 
             TO INQCOM-RESPONSE-CODE OF WS-COMMAREA.
           MOVE WS-COMMAREA TO DFHCOMMAREA.
       P999-EXIT.
           EXIT.
