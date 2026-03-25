;
;***************************************************************
;*       DUMP COM FILE TO HEX/ASCII                            *
;*       WRITTEN BY MARC BUFFET 2026                           *
;*       PUBLIC DOMAIN SOFTWARE                                *
;***************************************************************
;
;

REBOOT	EQU	0
BDOS	EQU	5
;
CONIN	EQU	1
CONOUT	EQU	2
PSTRING	EQU	9
RSTRING	EQU	10
VERSION	EQU	12
OPENF	EQU	15
CLOSEF	EQU	16
DELETEF	EQU	19
READS	EQU	20
WRITES	EQU	21
MAKEF	EQU	22
SETDMA	EQU	26
READR	EQU	33
WRITER	EQU	34
;
;
FCB		EQU		005CH
TPA		EQU		0100H
;
CR		EQU		13
LF		EQU		10
;
UARTD	EQU		20H			;Data address
UARTC	EQU		21H			;Control address
UARTS	EQU		21H			;Status address
;
RTSON  	EQU 	00100111B	; RTS ON -  RX and TX enable DTR on
RTSOFF 	EQU 	00000111B	; RTS OFF -  RX and TX enable DTR on
;
;
; PERSONAL BIOS CALLS
;
	ORG	0100H
;
;				
;---------------------------------------------------------------------------
;       DUMP COM FILE AS INTEL MDS
;---------------------------------------------------------------------------
;
GO:		LXI		SP,STACK	; Local stack
		CALL	USTEXT		; signon	
		DB		"Dump HEX/ASCII Ver 1.0.1-18/03/2026",CR,LF,0
;
		MVI		C,OPENF		;open the file
		LXI		D,FCB
		CALL	BDOS
		INR		A			; test if OK ?
		JNZ		WRTHX		; OK GO
;
		CALL	USTEXT
		DB		CR,LF,"Unable to open file",0
		JMP		REBOOT
;
;-----------------------------------------------------------------------
;       READ FILE AND DUMP TO CONSOLE
;-----------------------------------------------------------------------
;
WRTHX:	LXI		H,TPA		; start of ddress for HEX file
		SHLD	MEMW		; at storage		
		LXI		D,BUFFER	; standard buffer
		MVI		C,SETDMA	; set DMA
		CALL	BDOS		; for bdos	
;
WRTHX0:	LXI		D,FCB		; point to file
		MVI		C,READS		; read next record
		CALL	BDOS		; via bdos
		CPI		0			; OK ?
		JNZ		WRTHX3		; NO end of file
;
WRTHX1:	CALL	DISPLAY		; Go display ther buffer
		CALL	CRLF		; at end CRLF	
		LXI		D,16		; Add 128 to Display address
		LHLD	MEMW		; load current
		DAD		D			; add 1 buffer size	
		SHLD	MEMW		; save again
		JMP     WRTHX0		; next sector
;
WRTHX3:	MVI		C,CLOSEF	; close the
		LXI		D,FCB		; output file
		CALL	BDOS		;
		JMP		REBOOT
;                       
;-----------------------------------------------------------------------
; DISPLAY BUFFER  HEXIDECIMAL WITH SPACES EVRY 4 BYTES AND ASCII 
;-----------------------------------------------------------------------
;
DISPLAY:LXI		H,BUFFER		; point HL to buffer
        MVI     A,0             ; start line
        STA     CNTLINES        ; save it
ALOOPE: PUSH	H
		LHLD	MEMW
		CALL    HLOUT2          ; Display address (in hex) with 2 spaces
		POP		H
        MVI     D,16            ; 16 bytes / line
        PUSH    H               ; Save address
ALP1:   MOV     A,M             ; Get byte
        CALL    HPR             ; Output in hex
        CALL    SPACE           ; Space over
		MOV     A,D             ; Get count
        CPI     9               ; At boundary?
        CZ      SPACE           ; Yes, extra space
		MOV     A,D             ; Get count
		ANI     7               ; Mask for low bits
		CPI     5               ; At boundary?
		CZ      SPACE           ; Extra space
AL1:   	INX     H               ; Advance address
        DCR     D               ; Reduce count
        JNZ     ALP1            ; Do them all
        MVI     D,4             ; # separating spaces
AL2:    CALL    SPACE           ; Output a space
        DCR     D               ; Reduce count
        JNZ     AL2             ; And proceed
        POP     H
        MVI     D,16            ; 16 chars / display
AL3:    MOV     A,M             ; Get data byte
        CALL    OUTP            ; Display (if printable)
        INX     H               ; Advance to next
        DCR     D               ; Reduce count
        JNZ     AL3             ; Do them all                             
        LDA     CNTLINES        ; get current line
        INR     A               ; increment
        STA     CNTLINES        ; save again
        CPI     8               ; Line 8=end of buffer
        RZ		    			; next Buffer
        CALL    CRLF            ; CR LF
		LXI		D,16			; Add 128 to Display address
		PUSH	H
		LHLD	MEMW			; load current
		DAD		D				; add to buffer 
		SHLD	MEMW			; save again
		POP		H
        JMP     ALOOPE          ; And continue
;
;-----------------------------------------------------------------------
; WRITE A LINE - FEED AND CARRIAGE - RETURN TO CONSOLE
;-----------------------------------------------------------------------
;
CRLF:   MVI     C,0Dh           ; Carriage return
        CALL    USOUT           ; Output
        MVI     C,0Ah           ; Line - feed   
        JMP     USOUT

;
;-----------------------------------------------------------------------
; HL OUTPUT PLUS SPACE
;-----------------------------------------------------------------------   
;     
HLOUT2: CALL    HLOUT           ; Output value
        CALL    SPACE           ; Output a space
;
;-----------------------------------------------------------------------
; DISPLAY A SPACE ON THE CONSOLE
;-----------------------------------------------------------------------
;
SPACE:  MVI     C,' '           ; Get a space
        JMP     USOUT           ; Display it    
;
;
;-----------------------------------------------------------------------
; DISPLAY HL IN HEXIDECIMAL
;-----------------------------------------------------------------------
;
HLOUT:  MOV		A,H             ; Get HIGH byte 
        CALL    HPR             ; Output
        MOV     A,L             ; Get LOW byte
		CALL	HPR
		RET
		
;-----------------------------------------------------------------------------
;       HEX BYTE OUT TO PORT  
;-----------------------------------------------------------------------------
;
HPR:	PUSH    PSW			; SAVE VALUE
		RLC
		RLC			
		RLC
		RLC
		CALL    HPR1		; OUTPUT TO PORT
		POP     PSW			; GET BACK VALUE
HPR1:	ANI     15			; GET LEFT BEET
		ADI     '0'         ; MAKE DIGIT 0 - 9
		CPI     '9'+1
		MOV     C,A         ; TO C
		JC      USOUT
		ADI     7           ; ADJUST FOR A - F
		MOV     C,A         ; TO E
		JMP     USOUT      	; GO ECHO IT
;
;-----------------------------------------------------------------------
; DISPLAY A CHARACTER IF ITS PRINTABLE       
;-----------------------------------------------------------------------
;
OUTP:   CPI     ' '             ; < ' '
        JC      OUTP1           ; Invalid, exchange it
        CPI     7Fh             ; PrinTRNSLATE?
        MOV     C,A
        JC      USOUT           ; Ok to display
OUTP1:  MVI     C,'.'           ; Set to DOT to indicate invalid
        JMP     USOUT           ; And display

;
;------------------------------------------------------------------------------
;       CHARACTER  TO CONSOLE
;------------------------------------------------------------------------------
;
USOUT:	PUSH	B			; To be shure
		PUSH	D			; save all registers 
		PUSH	H			; :-)
		MOV		E,C			; char to E
		MVI		C,CONOUT	; tell Char Out	
		CALL	BDOS		; work bdos ....
		POP		H			; restore 
		POP		D
		POP		B
		RET
;
;
;------------------------------------------------------------------------------
;       TEXT TO CONSOLE
;------------------------------------------------------------------------------
;
USTEXT: XTHL				; GET STRING ADDRESS
UTXT1: 	MOV     A,M			; GET BYTE FROM IT
		ORA     A			; TEST IF EOS
		JZ      UTXT2		; OK END OF STRING
		MOV     C,A			; TO C
		CALL    USOUT		; OUTPUT IT
		INX     H			; POINTER++
		JMP     UTXT1		; JUMP ON
UTXT2:	INX     H			; ADJUST FOR RETURN
		XTHL				; RESET RETURN ADDRESS
		RET					; GO ON
;
;----------------------------------------------------------------------
;		STORAGE AREA AND STACK
;----------------------------------------------------------------------
;
;
MEMR:		DS	2,0
MEMW:		DS	2,0
CNTLINES:	DS	1,0     
;			
			DS		(($ & 0FF00H) + 256) - $,0
		
BUFFER:		DS		128,0
			DS      128,0
STACK   	EQU     $
			END		0
;
