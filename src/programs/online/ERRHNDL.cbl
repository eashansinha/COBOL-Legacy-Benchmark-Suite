IDENTIFICATION DIVISION.
PROGRAM-ID. ERRHNDL.
*****************************************************************
* Centralized Error Handler                                       *
* - Processes all online errors                                  *
* - Logs errors to DB2                                          *
* - Formats error messages                                       *
* - Controls error recovery                                      *
****************************************************************

ENVIRONMENT DIVISION.
* ENVIRONMENT DIVISION: System and file configuration
* Similar to configuration files or environment setup in modern applications

DATA DIVISION.
* DATA DIVISION: All variable and data structure declarations
* Similar to class properties or struct definitions in modern languages
WORKING-STORAGE SECTION.
* WORKING-STORAGE: Local variables that persist during program execution
* Like instance variables in OOP or static variables in functions
01  WS-ERROR-AREA.
   COPY ERRHND.

01  WS-DB2-AREA.
   EXEC SQL INCLUDE SQLCA END-EXEC.
   * EXEC SQL: Embedded SQL statements for database operations
   * Similar to SQL queries in modern database frameworks

01  WS-ERRLOG-RECORD.
   EXEC SQL BEGIN DECLARE SECTION END-EXEC.
   * EXEC SQL: Embedded SQL statements for database operations
   * DECLARE SECTION: Variables that can be used in SQL statements
   05 LOG-TIMESTAMP        PIC X(26).
   05 LOG-PROGRAM         PIC X(8).
   05 LOG-PARAGRAPH       PIC X(30).
   05 LOG-SQLCODE         PIC S9(9) COMP.  * COMP = binary storage for efficient numeric processing
   05 LOG-CICS-RESP       PIC S9(8) COMP.  * COMP = binary storage, similar to native int types
   05 LOG-SEVERITY        PIC X.
   05 LOG-MESSAGE         PIC X(80).
   05 LOG-TRACE-ID        PIC X(16).
   EXEC SQL END DECLARE SECTION END-EXEC.
   * End of SQL variable declarations

LINKAGE SECTION.
01  DFHCOMMAREA.
   COPY ERRHND.

PROCEDURE DIVISION.
* PROCEDURE DIVISION: Executable code section
* Similar to methods, functions, or main execution blocks in modern languages
   PERFORM P100-INIT-ERROR-HANDLER
      THRU P100-EXIT.
      * PERFORM statements are like function calls or subroutine invocations

   PERFORM P200-LOG-ERROR
      THRU P200-EXIT.
      * PERFORM statements are like function calls or subroutine invocations

   PERFORM P300-FORMAT-MESSAGE
      THRU P300-EXIT.
      * PERFORM statements are like function calls or subroutine invocations

   PERFORM P400-DETERMINE-ACTION
      THRU P400-EXIT.
      * PERFORM statements are like function calls or subroutine invocations

   * EXEC CICS: Embedded CICS commands for mainframe transaction processing
   * Similar to API calls in modern applications
   EXEC CICS RETURN END-EXEC.

P100-INIT-ERROR-HANDLER.
   MOVE DFHCOMMAREA TO WS-ERROR-AREA.

   MOVE FUNCTION CURRENT-DATE TO ERR-TIMESTAMP.

   IF ERR-TRACE-ID = SPACES
      MOVE FUNCTION RANDOM TO ERR-TRACE-ID
   END-IF.
P100-EXIT.
   EXIT.

P200-LOG-ERROR.
   MOVE ERR-TIMESTAMP    TO LOG-TIMESTAMP.
   MOVE ERR-PROGRAM      TO LOG-PROGRAM.
   MOVE ERR-PARAGRAPH    TO LOG-PARAGRAPH.
   MOVE ERR-SQLCODE      TO LOG-SQLCODE.
   MOVE ERR-CICS-RESP    TO LOG-CICS-RESP.
   MOVE ERR-SEVERITY     TO LOG-SEVERITY.
   MOVE ERR-MESSAGE      TO LOG-MESSAGE.
   MOVE ERR-TRACE-ID     TO LOG-TRACE-ID.

   * EXEC SQL: Embedded SQL statements for database operations
   * Similar to SQL queries in modern database frameworks
   * Colon prefix (:) indicates COBOL variable in SQL
   EXEC SQL
        INSERT INTO ERRLOG
        VALUES (:LOG-TIMESTAMP,
               :LOG-PROGRAM,
               :LOG-PARAGRAPH,
               :LOG-SQLCODE,
               :LOG-CICS-RESP,
               :LOG-SEVERITY,
               :LOG-MESSAGE,
               :LOG-TRACE-ID)
   END-EXEC.

   IF SQLCODE NOT = 0
      MOVE 'Error logging failed' TO ERR-MESSAGE
      SET ERR-FATAL TO TRUE
   END-IF.
P200-EXIT.
   EXIT.

P300-FORMAT-MESSAGE.
   STRING 'Error in ' DELIMITED BY SIZE
          ERR-PROGRAM DELIMITED BY SPACE
          ' - ' DELIMITED BY SIZE
          ERR-MESSAGE DELIMITED BY SIZE
          ' (' DELIMITED BY SIZE
          ERR-TRACE-ID DELIMITED BY SIZE
          ')' DELIMITED BY SIZE
          INTO ERR-MESSAGE.
P300-EXIT.
   EXIT.

P400-DETERMINE-ACTION.
   * EVALUATE is COBOL's switch statement for handling multiple conditions
   * Similar to switch/case in modern languages
   EVALUATE TRUE
       WHEN ERR-FATAL
            SET ERR-ABEND TO TRUE
       WHEN ERR-WARNING
            SET ERR-CONTINUE TO TRUE
       WHEN ERR-INFO
            SET ERR-CONTINUE TO TRUE
       WHEN OTHER
            SET ERR-RETURN TO TRUE
   END-EVALUATE.

   MOVE WS-ERROR-AREA TO DFHCOMMAREA.
P400-EXIT.
   EXIT.                  