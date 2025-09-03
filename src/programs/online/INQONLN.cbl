       IDENTIFICATION DIVISION.
       PROGRAM-ID. INQONLN.
      *****************************************************************
      * Portfolio Online Inquiry Main Handler                           *
      * - Handles CICS portfolio inquiry transactions                   *
      * - Manages screen interactions                                   *
      * - Processes portfolio lookups                                   *
      * - Interfaces with DB2 for history                              *
      *****************************************************************
       
       ENVIRONMENT DIVISION.
      * ENVIRONMENT DIVISION: Defines system configuration
      * In modern terms: like configuration files or environment setup
       
       DATA DIVISION.
      * DATA DIVISION: All variable and data structure declarations
      * Similar to class properties or struct definitions in modern languages
       WORKING-STORAGE SECTION.
      * WORKING-STORAGE: Local variables that persist during program execution
      * Like instance variables in OOP or static variables in functions
       01  WS-COMMAREA.
           COPY INQCOM.
           
       01  WS-FLAGS.
           05 WS-END-OF-SESSION       PIC X VALUE 'N'.
      * 88-level condition names work like boolean constants or enums
      * in modern languages, providing readable condition checking
              88 SESSION-ACTIVE             VALUE 'N'.
              88 SESSION-TERMINATED         VALUE 'Y'.
      * COMP indicates binary storage format for efficient numeric processing
      * Similar to native integer types in modern languages (like int32)
           05 WS-RESPONSE-CODE        PIC S9(8) COMP.
           
       01  WS-ERROR-AREA.
           COPY ERRHND.
           
       01  WS-SECURITY-REQUEST.
           05 SEC-REQUEST-TYPE     PIC X.
           05 SEC-USER-ID          PIC X(8).
           05 SEC-RESOURCE-NAME    PIC X(8).
           05 SEC-ACCESS-TYPE      PIC X(8).
      * COMP indicates binary storage format for efficient numeric processing
      * Similar to native integer types in modern languages (like int32)
           05 SEC-RESPONSE-CODE    PIC S9(8) COMP.
           05 SEC-ERROR-INFO       PIC X(80).
           
       LINKAGE SECTION.
       01  DFHCOMMAREA.
           COPY INQCOM.
           
       PROCEDURE DIVISION.
      * PROCEDURE DIVISION: Contains the executable code section
      * Similar to methods, functions, or main execution blocks in modern languages
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - setting up error handlers
           EXEC CICS HANDLE CONDITION
                     ERROR(P900-ERROR-ROUTINE)
                     PGMIDERR(P900-ERROR-ROUTINE)
                     NOTFND(P900-ERROR-ROUTINE)
           END-EXEC.
           
      * PERFORM statements are like function calls or subroutine invocations
      * in modern languages - calling P100-PROCESS-REQUEST repeatedly
           PERFORM P100-PROCESS-REQUEST
              THRU P100-EXIT
              UNTIL SESSION-TERMINATED.
              
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - returning control to CICS
           EXEC CICS RETURN 
           END-EXEC.
           
       P100-PROCESS-REQUEST.
           MOVE LOW-VALUES TO WS-COMMAREA.
           
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - receiving user input from screen
           EXEC CICS RECEIVE MAP('INQMAP')
                     MAPSET('INQSET')
                     INTO(WS-COMMAREA)
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
           
      * EVALUATE is COBOL's switch statement for handling multiple conditions
      * Similar to switch/case in modern languages
           EVALUATE WS-COMMAREA-FUNCTION
               WHEN 'MENU'
      * PERFORM statements are like function calls - calling menu display routine
                    PERFORM P200-DISPLAY-MENU
                       THRU P200-EXIT
               WHEN 'INQP'
      * PERFORM statements are like function calls - calling portfolio inquiry
                    PERFORM P300-PORTFOLIO-INQUIRY
                       THRU P300-EXIT
               WHEN 'INQH'
      * PERFORM statements are like function calls - calling history inquiry
                    PERFORM P400-HISTORY-INQUIRY
                       THRU P400-EXIT
               WHEN 'EXIT'
                    SET SESSION-TERMINATED TO TRUE
               WHEN OTHER
      * PERFORM statements are like function calls - calling error handler
                    PERFORM P900-ERROR-ROUTINE
                       THRU P900-EXIT
           END-EVALUATE.
           
      * PERFORM statements are like function calls - calling security validation
           PERFORM P050-SECURITY-CHECK
              THRU P050-EXIT.
              
           IF SEC-RESPONSE-CODE NOT = 0
              MOVE SEC-ERROR-INFO 
                TO WS-ERROR-MESSAGE
      * PERFORM statements are like function calls - calling error handler
              PERFORM P900-ERROR-ROUTINE
                 THRU P900-EXIT
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - early return on error
              EXEC CICS RETURN END-EXEC
           END-IF.
       P100-EXIT.
           EXIT.
           
       P200-DISPLAY-MENU.
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - sending screen display to user
           EXEC CICS SEND MAP('INQMNU')
                     MAPSET('INQSET')
                     ERASE
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
       P200-EXIT.
           EXIT.
           
       P300-PORTFOLIO-INQUIRY.
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - calling another program
           EXEC CICS LINK PROGRAM('INQPORT')
                     COMMAREA(WS-COMMAREA)
                     LENGTH(LENGTH OF WS-COMMAREA)
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
       P300-EXIT.
           EXIT.
           
       P400-HISTORY-INQUIRY.
      * EXEC CICS contains embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - calling history inquiry program
           EXEC CICS LINK PROGRAM('INQHIST')
                     COMMAREA(WS-COMMAREA)
                     LENGTH(LENGTH OF WS-COMMAREA)
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
       P400-EXIT.
           EXIT.
           
       P900-ERROR-ROUTINE.
           MOVE 'INQONLN' TO ERR-PROGRAM.
           MOVE 'P900-ERROR-ROUTINE' TO ERR-PARAGRAPH.
           MOVE EIBRESP TO ERR-CICS-RESP.
           MOVE EIBRESP2 TO ERR-CICS-RESP2.
           SET ERR-WARNING TO TRUE.
           
           EXEC CICS LINK PROGRAM('ERRHNDL')
                     COMMAREA(WS-ERROR-AREA)
                     LENGTH(LENGTH OF WS-ERROR-AREA)
           END-EXEC.
           
           IF ERR-ABEND
              EXEC CICS ABEND ABCODE('IERR') END-EXEC
           END-IF.
           
           MOVE ERR-MESSAGE TO WS-ERROR-MESSAGE.
       P900-EXIT.
           EXIT.
           
       P050-SECURITY-CHECK.
           MOVE 'V' TO SEC-REQUEST-TYPE.
           
           EXEC CICS ASSIGN
                     USERID(SEC-USER-ID)
           END-EXEC.
           
           EXEC CICS LINK PROGRAM('SECMGR')
                     COMMAREA(WS-SECURITY-REQUEST)
                     LENGTH(LENGTH OF WS-SECURITY-REQUEST)
           END-EXEC.
           
           IF SEC-RESPONSE-CODE = 0
              MOVE 'A' TO SEC-REQUEST-TYPE
              MOVE 'INQONLN' TO SEC-RESOURCE-NAME
              MOVE 'READ' TO SEC-ACCESS-TYPE
              
              EXEC CICS LINK PROGRAM('SECMGR')
                        COMMAREA(WS-SECURITY-REQUEST)
                        LENGTH(LENGTH OF WS-SECURITY-REQUEST)
              END-EXEC
              
              IF SEC-RESPONSE-CODE = 0
                 MOVE 'L' TO SEC-REQUEST-TYPE
                 
                 EXEC CICS LINK PROGRAM('SECMGR')
                           COMMAREA(WS-SECURITY-REQUEST)
                           LENGTH(LENGTH OF WS-SECURITY-REQUEST)
                 END-EXEC
              END-IF
           END-IF.
       P050-EXIT.
           EXIT.              