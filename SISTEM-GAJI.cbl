       IDENTIFICATION DIVISION.
       PROGRAM-ID. SISTEM-GAJI-V3.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FILE-GAJI ASSIGN TO 'GAJI.TXT'
           ORGANIZATION IS SEQUENTIAL.
           SELECT FILE-SLIP ASSIGN TO 'SLIP-GAJI.TXT'
           ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD FILE-GAJI.
       01  RECORD-GAJI.
           05  NIP           PIC 9(10).
           05  NAMA          PIC X(20).
           05  JAM-KERJA     PIC 9(3).
           05  GAJI-PER-JAM  PIC 9(6).
       
       FD FILE-SLIP.
       01  RECORD-SLIP       PIC X(30).

       WORKING-STORAGE SECTION.
       01  WS-TOTAL-GAJI  PIC 9(8)V99.
       01  WS-GAJI-EDIT   PIC Z,ZZZ,ZZ9.99.
       01  WS-COUNT       PIC 9(3) VALUE 0.
       01  WS-HALAMAN     PIC 9(3) VALUE 1.
       01  WS-JAM-INPUT   PIC X(10).
       01  WS-GAJI-INPUT  PIC X(10).
       01  WS-JAM-NUM     PIC 9(3).
       01  WS-GAJI-NUM    PIC 9(6).
       01  WS-LAGI        PIC X VALUE 'Y'.
       01  WS-VALID       PIC X.
       01  WS-DATE.
           05  WS-TAHUN   PIC 9(4).
           05  WS-BULAN   PIC 9(2).
           05  WS-HARI    PIC 9(2).
       01  WS-TGL-EDIT       PIC X(10).

       PROCEDURE DIVISION.
       MAIN-PROCESS.
           DISPLAY "SISTEM PENGGAJIAN KARYAWAN".
           DISPLAY " ".

           OPEN OUTPUT FILE-GAJI.

           PERFORM INPUT-DATA UNTIL WS-LAGI = 'N'.
           
           CLOSE FILE-GAJI.

           DISPLAY " ".
           DISPLAY "Data tersimpan. Membuat slip gaji...".
           DISPLAY " ".

           OPEN INPUT FILE-GAJI.
           OPEN OUTPUT FILE-SLIP.

           PERFORM TULIS-HEADING.
           PERFORM PROSES-SLIP UNTIL RECORD-GAJI = SPACES.
           
           CLOSE FILE-SLIP.
           CLOSE FILE-GAJI.
           
           DISPLAY "Slip gaji telah dibuat di file SLIP-GAJI.TXT".
           DISPLAY "Proses selesai.".
           
           STOP RUN.

       INPUT-DATA.
           DISPLAY "Masukkan NIP: " WITH NO ADVANCING.
           ACCEPT NIP.

           DISPLAY "Masukkan Nama: " WITH NO ADVANCING.
           ACCEPT NAMA.

           PERFORM VALIDASI-JAM.
           MOVE WS-JAM-NUM TO JAM-KERJA.

           PERFORM VALIDASI-GAJI.
           MOVE WS-GAJI-NUM TO GAJI-PER-JAM.

           WRITE RECORD-GAJI.
           DISPLAY "Input data lagi? (Y/N): " WITH NO ADVANCING.
           ACCEPT WS-LAGI.
           IF WS-LAGI = 'N' THEN MOVE 'N' TO WS-LAGI
           ELSE MOVE 'Y' TO WS-LAGI.

       VALIDASI-JAM.
           MOVE 'N' TO WS-VALID.
           PERFORM UNTIL WS-VALID = 'Y'
               DISPLAY "Masukkan Jam Kerja: " WITH NO ADVANCING
               ACCEPT WS-JAM-INPUT
               MOVE FUNCTION TEST-NUMVAL(WS-JAM-INPUT) TO WS-VALID
               IF WS-VALID = 0 THEN
                   MOVE 'Y' TO WS-VALID
                   MOVE FUNCTION NUMVAL(WS-JAM-INPUT) TO WS-JAM-NUM
               ELSE
                   DISPLAY "Error: Input harus berupa angka!"
               END-IF
           END-PERFORM.
       
       VALIDASI-GAJI.
           MOVE 'N' TO WS-VALID.
           PERFORM UNTIL WS-VALID = 'Y'
               DISPLAY "Masukkan Gaji per Jam " WITH NO ADVANCING
               ACCEPT WS-GAJI-INPUT
               MOVE FUNCTION TEST-NUMVAL(WS-GAJI-INPUT) TO WS-VALID
               IF WS-VALID = 0 THEN
                   MOVE 'Y' TO WS-VALID
                   MOVE FUNCTION NUMVAL(WS-GAJI-INPUT) TO WS-GAJI-NUM
               ELSE
                   DISPLAY "Error: Input harus berupa angka!"
               END-IF
           END-PERFORM.

       TULIS-HEADING.
           ACCEPT WS-DATE FROM DATE YYYYMMDD.

           STRING WS-HARI "-" WS-BULAN "-" WS-TAHUN INTO WS-TGL-EDIT.
           MOVE WS-TGL-EDIT TO WS-TGL-EDIT.

           MOVE "======================================" TO RECORD-SLIP.
           WRITE RECORD-SLIP.

           MOVE "          SLIP GAJI KARYAWAN          " TO RECORD-SLIP.
           WRITE RECORD-SLIP.

           MOVE "======================================" TO RECORD-SLIP.
           WRITE RECORD-SLIP.

           STRING "Tanggal Cetak: " WS-TGL-EDIT INTO RECORD-SLIP.
           WRITE RECORD-SLIP.

           STRING "Halaman: " WS-HALAMAN INTO RECORD-SLIP.
           WRITE RECORD-SLIP.

           MOVE "======================================" TO RECORD-SLIP.
           WRITE RECORD-SLIP.

           MOVE " " TO RECORD-SLIP.
           WRITE RECORD-SLIP.

       PROSES-SLIP.
           READ FILE-GAJI INTO RECORD-GAJI
               AT END MOVE SPACES TO RECORD-GAJI
           END-READ.

           IF RECORD-GAJI NOT = SPACES THEN
               ADD 1 TO WS-COUNT
               IF JAM-KERJA > 160 THEN
                   COMPUTE WS-TOTAL-GAJI = (160 * GAJI-PER-JAM) + 
                       ((JAM-KERJA - 160) * GAJI-PER-JAM * 1.5)
               ELSE
                   COMPUTE WS-TOTAL-GAJI = JAM-KERJA * GAJI-PER-JAM
               END-IF

               MOVE WS-TOTAL-GAJI TO WS-GAJI-EDIT

               MOVE SPACES TO RECORD-SLIP
               STRING
                   "NIP : " NIP DELIMITED BY SIZE
                   INTO RECORD-SLIP
               END-STRING
               WRITE RECORD-SLIP
               
               MOVE SPACES TO RECORD-SLIP
               STRING
                   "Nama : " NAMA DELIMITED BY SIZE
                   INTO RECORD-SLIP
               END-STRING
               WRITE RECORD-SLIP

               MOVE SPACES TO RECORD-SLIP
               STRING
                   "Jam Kerja : " JAM-KERJA DELIMITED BY SIZE
                   INTO RECORD-SLIP
               END-STRING
               WRITE RECORD-SLIP

               MOVE SPACES TO RECORD-SLIP
               STRING
                   "Gaji per Jam : Rp " GAJI-PER-JAM DELIMITED BY SIZE
                   INTO RECORD-SLIP
               END-STRING
               WRITE RECORD-SLIP

               MOVE SPACES TO RECORD-SLIP
               STRING
                   "Total Gaji : Rp " WS-TOTAL-GAJI DELIMITED BY SIZE
                   INTO RECORD-SLIP
               END-STRING
               WRITE RECORD-SLIP

               MOVE " " TO RECORD-SLIP
               WRITE RECORD-SLIP

               MOVE "Hormat Saya," TO RECORD-SLIP.
               WRITE RECORD-SLIP.

               MOVE "Admin Sistem" TO RECORD-SLIP.
               WRITE RECORD-SLIP.

               MOVE ALL "-" TO RECORD-SLIP.
               WRITE RECORD-SLIP.

               DISPLAY "Slip gaji untuk " NAMA "telah berhasil dibuat."

               IF WS-COUNT = 2 THEN
                   MOVE 0 TO WS-COUNT
                   ADD 1 TO WS-HALAMAN
                   MOVE " " TO RECORD-SLIP
                   WRITE RECORD-SLIP
                   PERFORM TULIS-HEADING
           END-IF.
