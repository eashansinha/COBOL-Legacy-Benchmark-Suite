      *================================================================*
      * Copybook Name: PORTFLIO
      * Description: Portfolio Master Record Layout
      * Author: [Author name]
      * Date Written: 2024-03-20
      * Maintenance Log:
      * Date       Author        Description
      * ---------- ------------- -------------------------------------
      * 2024-03-20 [Author]     Initial Creation
      *
      * COBOL DATA STRUCTURE EXPLANATION FOR MODERN DEVELOPERS:
      * This copybook defines a hierarchical data structure similar to
      * a struct in C or a class in OOP languages. The numbers (01, 05, 10)
      * indicate hierarchy levels. PICTURE clauses define data types.
      *================================================================*
       01  PORT-RECORD.
      * 01 level: Top-level record (like a class or struct)
           05  PORT-KEY.
      * 05 level: Group item (like a nested object or struct member)
               10  PORT-ID             PIC X(8).      
               10  PORT-ACCOUNT-NO     PIC X(10).     
           05  PORT-CLIENT-INFO.
               10  PORT-CLIENT-NAME    PIC X(30).     
               10  PORT-CLIENT-TYPE    PIC X(1).      
      * 88-level: Condition names (like enums or boolean constants)
                   88  PORT-INDIVIDUAL    VALUE 'I'.   
                   88  PORT-CORPORATE     VALUE 'C'.   
                   88  PORT-TRUST         VALUE 'T'.   
           05  PORT-PORTFOLIO-INFO.
               10  PORT-CREATE-DATE    PIC 9(8).      
               10  PORT-LAST-MAINT     PIC 9(8).      
               10  PORT-STATUS         PIC X(1).      
                   88  PORT-ACTIVE       VALUE 'A'.   
                   88  PORT-CLOSED       VALUE 'C'.   
                   88  PORT-SUSPENDED    VALUE 'S'.   
           05  PORT-FINANCIAL-INFO.
      * PIC S9(13)V99 COMP-3: Signed decimal with 13 integer + 2 decimal places
      * COMP-3: Packed decimal format (efficient storage for numeric data)
      * Similar to decimal(15,2) in SQL or BigDecimal in Java
               10  PORT-TOTAL-VALUE    PIC S9(13)V99 COMP-3.
               10  PORT-CASH-BALANCE   PIC S9(13)V99 COMP-3.
           05  PORT-AUDIT-INFO.
               10  PORT-LAST-USER      PIC X(8).
               10  PORT-LAST-TRANS     PIC 9(8).
           05  PORT-FILLER            PIC X(50).  