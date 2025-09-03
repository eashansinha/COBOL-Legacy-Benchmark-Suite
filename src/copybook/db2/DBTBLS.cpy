      *================================================================*
      * DB2 Table Definitions
      * Version: 1.0
      * Date: 2024
      *
      * COBOL-DB2 INTEGRATION FOR MODERN DEVELOPERS:
      * These structures map to DB2 database tables and are used in
      * embedded SQL statements. Similar to ORM entity classes or
      * data transfer objects (DTOs) in modern applications.
      *================================================================*
      
      *----------------------------------------------------------------*
      * Position History Table
      *----------------------------------------------------------------*
       01  POSHIST-RECORD.
      * Position History table record structure
      * Maps to database columns - used in embedded SQL statements
           05  PH-ACCOUNT-NO        PIC X(8).        
           05  PH-PORTFOLIO-ID      PIC X(10).       
           05  PH-TRANS-DATE        PIC X(10).       
           05  PH-TRANS-TIME        PIC X(8).        
           05  PH-TRANS-TYPE        PIC X(2).        
           05  PH-SECURITY-ID       PIC X(12).       
      * Financial amounts using packed decimal for precision
      * PIC S9(12)V9(3) COMP-3: 12 integer + 3 decimal places, packed format
           05  PH-QUANTITY          PIC S9(12)V9(3) COMP-3.
           05  PH-PRICE             PIC S9(12)V9(3) COMP-3.
           05  PH-AMOUNT            PIC S9(13)V9(2) COMP-3.
           05  PH-FEES              PIC S9(13)V9(2) COMP-3.
           05  PH-TOTAL-AMOUNT      PIC S9(13)V9(2) COMP-3.
           05  PH-COST-BASIS        PIC S9(13)V9(2) COMP-3.
           05  PH-GAIN-LOSS         PIC S9(13)V9(2) COMP-3.
           05  PH-PROCESS-DATE      PIC X(10).
           05  PH-PROCESS-TIME      PIC X(8).
           05  PH-PROGRAM-ID        PIC X(8).
           05  PH-USER-ID           PIC X(8).
           05  PH-AUDIT-TIMESTAMP   PIC X(26).
      
      *----------------------------------------------------------------*
      * Error Log Table
      *----------------------------------------------------------------*
       01  ERRLOG-RECORD.
      * Error logging table structure for audit trail
           05  EL-ERROR-TIMESTAMP   PIC X(26).       
           05  EL-PROGRAM-ID        PIC X(8).        
           05  EL-ERROR-TYPE        PIC X(1).        
      * Error type categories using 88-level condition names
               88  EL-TYPE-SYSTEM     VALUE 'S'.     
               88  EL-TYPE-APP        VALUE 'A'.     
               88  EL-TYPE-DATA       VALUE 'D'.     
           05  EL-ERROR-SEVERITY    PIC S9(4) COMP. 
      * Severity levels (like log levels in modern logging frameworks)
               88  EL-SEV-INFO        VALUE 1.       
               88  EL-SEV-WARN        VALUE 2.       
               88  EL-SEV-ERROR       VALUE 3.       
               88  EL-SEV-SEVERE      VALUE 4.       
           05  EL-ERROR-CODE        PIC X(8).
           05  EL-ERROR-MESSAGE     PIC X(200).
           05  EL-PROCESS-DATE      PIC X(10).
           05  EL-PROCESS-TIME      PIC X(8).
           05  EL-USER-ID           PIC X(8).
           05  EL-ADDITIONAL-INFO   PIC X(500).  