       01  REC.
           05  N PIC 9(2).
           05  OUTER OCCURS 2 TIMES.
               10 INNER OCCURS DEPENDING ON N PIC X(5).
