        IDENTIFICATION DIVISION.
       PROGRAM-ID. INQPORT.
      *****************************************************************
      * Portfolio Position Inquiry Handler                              *
      * - Retrieves current portfolio positions                        *
      * - Formats position data for display                            *
      * - Handles VSAM and DB2 access                                  *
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
           
       01  WS-POSITION-RECORD.
           COPY POSREC.
           
       01  WS-DB2-POSITION.
      * EXEC SQL: Embedded SQL statements for database operations
      * Similar to SQL queries in modern database frameworks
           EXEC SQL INCLUDE SQLPOS END-EXEC.
           
       01  WS-FLAGS.
      * PIC S9(8) COMP: Signed 32-bit binary integer for efficient processing
      * COMP indicates binary storage format, similar to native int types in modern languages
           05 WS-RESPONSE-CODE        PIC S9(8) COMP.
           05 WS-POSITION-FOUND       PIC X VALUE 'N'.
      * 88-level condition names work like boolean constants or enums in modern languages
      * Provide readable condition checking instead of comparing values directly
              88 POSITION-EXISTS           VALUE 'Y'.
              88 NO-POSITION               VALUE 'N'.
              
       01  WS-MAP-FIELDS.
           05 WS-ACCOUNT-LABEL        PIC X(10) VALUE 'Account:'.
           05 WS-FUND-LABEL          PIC X(10) VALUE 'Fund ID:'.
           05 WS-UNITS-LABEL         PIC X(10) VALUE 'Units:'.
           05 WS-COST-LABEL          PIC X(15) VALUE 'Cost Basis:'.
           05 WS-VALUE-LABEL         PIC X(15) VALUE 'Market Value:'.
           
       LINKAGE SECTION.
       01  DFHCOMMAREA.
           COPY INQCOM.
           
       PROCEDURE DIVISION.
      * PROCEDURE DIVISION: Executable code section
      * Similar to methods, functions, or main execution blocks in modern languages
      * PERFORM statements are like function calls or subroutine invocations in modern languages
      * THRU indicates a range of paragraphs to execute (from start paragraph through exit paragraph)
           PERFORM P100-INIT-PROGRAM
              THRU P100-EXIT.
              
           PERFORM P200-GET-POSITION
              THRU P200-EXIT.
              
           IF POSITION-EXISTS
              PERFORM P300-FORMAT-DISPLAY
                 THRU P300-EXIT
           ELSE
              PERFORM P900-NOT-FOUND
                 THRU P900-EXIT
           END-IF.
              
      * EXEC CICS: Embedded CICS commands for mainframe transaction processing
      * Similar to API calls in modern applications - returns control to CICS
           EXEC CICS RETURN END-EXEC.
           
       P100-INIT-PROGRAM.
           MOVE LOW-VALUES TO WS-POSITION-RECORD
           MOVE DFHCOMMAREA TO WS-COMMAREA.
           
      * EXEC CICS: Embedded CICS commands for mainframe transaction processing
      * HANDLE CONDITION: Set up error handling routines (like try/catch blocks)
           EXEC CICS HANDLE CONDITION
                     ERROR(P999-ERROR-ROUTINE)
                     NOTFND(P900-NOT-FOUND)
           END-EXEC.
       P100-EXIT.
           EXIT.
           
       P200-GET-POSITION.
           MOVE WS-COMMAREA-ACCOUNT-NO 
             TO POSITION-ACCOUNT OF WS-POSITION-RECORD.
             
      * EXEC CICS: Embedded CICS commands for mainframe transaction processing
      * READ FILE: Read record from VSAM file (like database query or file I/O)
           EXEC CICS READ FILE('POSFILE')
                     INTO(WS-POSITION-RECORD)
                     RIDFLD(POSITION-ACCOUNT OF WS-POSITION-RECORD)
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
           
           IF WS-RESPONSE-CODE = DFHRESP(NORMAL)
              SET POSITION-EXISTS TO TRUE
           ELSE
              SET NO-POSITION TO TRUE
           END-IF.
       P200-EXIT.
           EXIT.
           
       P300-FORMAT-DISPLAY.
      * EXEC CICS: Embedded CICS commands for mainframe transaction processing
      * SEND MAP: Display screen map to user (like rendering a web page or UI form)
           EXEC CICS SEND MAP('POSMAP')
                     MAPSET('INQSET')
                     FROM(WS-POSITION-RECORD)
                     ERASE
                     RESP(WS-RESPONSE-CODE)
           END-EXEC.
       P300-EXIT.
           EXIT.
           
       P900-NOT-FOUND.
           MOVE 'Position not found for account' 
             TO INQCOM-ERROR-MSG OF WS-COMMAREA.
           MOVE WS-COMMAREA TO DFHCOMMAREA.
       P900-EXIT.
           EXIT.
           
       P999-ERROR-ROUTINE.
           MOVE 'Error accessing position data' 
             TO INQCOM-ERROR-MSG OF WS-COMMAREA.
           MOVE WS-RESPONSE-CODE 
             TO INQCOM-RESPONSE-CODE OF WS-COMMAREA.
           MOVE WS-COMMAREA TO DFHCOMMAREA.
       P999-EXIT.
           EXIT.
