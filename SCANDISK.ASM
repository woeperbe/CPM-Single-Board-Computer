;
;
BIOS		EQU		0F003H
;
CBOOT		EQU		BIOS-3		; Cold start routine
WBOOT		EQU		BIOS		; Warm boot - reload command processor
CONST		EQU		BIOS+3		; Console status
CONIN		EQU		BIOS+6		; Console input
CONOUT		EQU		BIOS+9		; Console output
LIST		EQU		BIOS+12		; Printer output
PUNCH		EQU		BIOS+15		; Paper tape punch output
READER		EQU		BIOS+18		; Paper tape reader input
HOME		EQU		BIOS+21		; Move disc head to track 0
SETDISK		EQU		BIOS+24		; Select disc drive
SETTRK		EQU		BIOS+27		; Set track number
SETSEC		EQU		BIOS+30		; Set sector number
SETDMA		EQU		BIOS+33		; Set DMA address
READ		EQU		BIOS+36		; Read a sector
WRITE		EQU		BIOS+39		; Write a sector
LISTST		EQU		BIOS+42		; Status of list device
SECTRAN		EQU		BIOS+45		; Sector translation for skewing
;
PRTMSG		EQU		BIOS+54		; Print message following this call
;
;
;
			ORG		0100H
;
;
			LXI		SP,STACK
			MVI		A,0
			STA		CURTRACK
			INR		A
			STA		CURSECTOR
			MVI		C,0
			CALL	SETDISK
			SHLD	DPB
			CALL	SHOW
;
;
SCAN0:		LDA		CURTRACK
			MOV		C,A
			MVI		B,0
			CALL	SETTRK
			
			LDA     CURSECTOR        ; get wanted sector
			CALL    TRANSLATE       ; translate it
			MOV     C,A             ; back to BC
			MVI     B,0             ;
			CALL    SETSEC          ; set the sector to read
			
			LXI		B,BUFFER
			CALL	SETDMA
			CALL	READ
			ADI		'A'
			MOV		C,A
			CALL	CONOUT
			LXI		H,CURSECTOR
			INR		M
			MOV		A,M
			CPI		28
			JNZ		SCAN0
			CALL	SHOW
			MVI		M,1
			MVI		C,13
			CALL	CONOUT
			MVI		C,10
			CALL	CONOUT
			LXI		H,CURTRACK
			INR		M
			MOV		A,M
			CPI		84
			JNZ		SCAN0
			JMP		WBOOT
			
SHOW:		PUSH	H
			PUSH	D
			PUSH	B
			PUSH	PSW
			CALL	PRTMSG					; display progress	
			DB		"Track:",0
			LDA		CURTRACK				; track
			CPI		10
			JNC		SHOW1
			MVI		C,' '
			CALL	CONOUT
SHOW1:		LDA		CURTRACK
			MOV		L,A						; to HL
			MVI		H,0
			CALL	DECOUT					; print it
			MVI		C,' '
			CALL	CONOUT
			POP		PSW
			POP		B
			POP		D
			POP		H
			RET	


TRANSLATE: 	PUSH 	PSW             ; Sve sector
			LHLD    DPB		        ; Get translate table
			MOV     A,L             ; Check if TAble is 0
			ORA     H               ; by comparing H to L
			JZ      NOTRANS         ; now should be non zero
			POP     PSW             ; get back sector
			MOV     E,A             ; to
			MVI     D,0             ; DE
			DAD     D               ; Add to start of table
			MOV     A,M             ; get new sector value
			RET                     ; and return
NOTRANS:	POP     PSW             ; no table return same value
			RET                     ; return			
			
;-----------------------------------------------------------------------
; ** BINAIR TO ASCII  5 DIGITS IN HL
;-----------------------------------------------------------------------
;
DECOUT:			MVI		B,80H				; flag to no print
				LXI		D,-10000			; setup 10000
				CALL	DECNO				; see how many
				LXI		D,-1000				; setup 1000
				CALL	DECNO				; see howmany
				LXI		D,-100				; setup 100
				CALL	DECNO				; see how many
				LXI		D,-10				; setup 10
				CALL	DECNO				; see howmany
				MVI		B,0					; clear inhibit print flag
				LXI		D,-1				; setup 1
DECNO:			INR		B					; see howmany
				DAD		D					; substract it
				JC		DECNO				; carry ?
				DCR		B					; yes adjust count
				XCHG						; to de
				XRA		A					; clear carry clear acu
				SUB		L					; substarct l
				MOV		L,A					; save l
				MVI		A,0					; save carry but a to 0
				SBB		H					; substract h
				MOV		H,A					; save h
				XCHG						; back to hl
				DAD		D					; readd
				MOV		A,B					; get no print flag
				CPI		80H					; still set
				RZ							; yes then return
				MOV		A,B					; get flag
				ANI		7FH					; mask out flag
				ORI		'0'					; make ascii  
				PUSH	H					; save hl
				MOV		C,A	
				CALL	CONOUT				; echo it
				POP		H					; restore hl
				MVI		B,0					; disable flag now
				RET				
;
CURTRACK	DB		0
CURSECTOR	DB		0
DPB:		DW		0

BUFFER:		DS		128,0			 
;
			DS		64,0
STACK		EQU		$
;
			END		0
;