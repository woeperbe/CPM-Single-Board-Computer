;
;***************************************************************
;*       UPLOAD COM FILE TO INTEL MDS                          *
;*       WRITTEN BY MARC BUFFET 2026                          *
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
BUFFER	EQU		080H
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
		DB		"COM TO HEX Ver 1.0-26/02/2026",CR,LF,0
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
;       READ INTEL MDS OR HEX DUMP FILE FROM PORT
;-----------------------------------------------------------------------
;
WRTHX:	LXI		H,TPA		; start of ddress for HEX file
		SHLD	MEMW		; at storage		
		LXI		H,BUFFER	; standard buffer
		SHLD	MEMR		; Local buffer
		XCHG				; to DE
		MVI		C,SETDMA	; set DMA
		CALL	BDOS		; for bdos	
		LXI		D,FCB		; Buffer ( 128 bytes )
		MVI		C,READS		; write sequential
		CALL	BDOS		; to the open file
		INR		A			; OK ?
		JZ		REBOOT		; No error
WRTHX0:	LHLD    MEMR		; get local buffer
		MOV		A,H			; get high
		CPI		01H			; is it at end of buffer ?
		JNZ		WRTHX1		; no go on	
		LXI		H,BUFFER	; reset 	
		SHLD	MEMR		; buffer pointer
		LXI		D,FCB		; point to file
		MVI		C,READS		; read next record
		CALL	BDOS		; via bdos
		CPI		0			; OK ?
		JNZ		WRTHX3		; NO end of file
WRTHX1:	MVI     C,':'		; start hex dump
		CALL	USOUT		;
		XRA		A			; clear crc
		STA		CRC			;
		MVI     A,32		; 20 hex bytes / line
		CALL    HXPOUT      ; output record length
		LHLD    MEMW		; HEX dump address pointer
		MOV     A,H
		CALL    HXPOUT      ; output address high
		MOV     A,L
		CALL    HXPOUT      ; output addresss low
		MVI     A,0
		CALL    HXPOUT      ; output record type
		MVI     A,32        ; setup counter
		STA		COUNT
WRTHX2:	LHLD	MEMR
		MOV     A,M
		INX     H
		SHLD    MEMR
		CALL    HXPOUT      ; output byte
		LDA		COUNT
		DCR		A
		STA		COUNT
		CPI		0
		JNZ     WRTHX2      ; loop until 20 bytes done
		LDA     CRC
		CMA
		INR     A
		CALL    HXPOUT      ; output crc byte
		MVI     C,13        ; and new line
		CALL    USOUT       ; as carriage return
		MVI     C,10        ; and linefeed
		CALL    USOUT
		LHLD	MEMW
		LXI		D,20H
		DAD		D
		SHLD	MEMW
		JMP     WRTHX0
;
WRTHX3:	CALL    USTEXT      ; send eof record
		DB      ':00000001FF',13,10,26,0
		MVI		C,CLOSEF	; close the
		LXI		D,FCB		; output file
		CALL	BDOS		;
		JMP		REBOOT


;
;-----------------------------------------------------------------------------
;       HEX BYTE OUT TO PORT  AND UPDATE CRC
;-----------------------------------------------------------------------------
;
HXPOUT: PUSH    PSW			; save value
		MOV     C,A			; to c
		LDA     CRC			; get crc
		ADD     C			; add new byte
		STA     CRC			; save back
		MOV     A,C			; get back byte
		RLC
		RLC			
		RLC
		RLC
		CALL    HXOUT1		; output to port
		POP     PSW			; get back value
HXOUT1:	ANI     15			; get left byte
		ADI     '0'         ; make digit 0 - 9
		CPI     '9'+1
		MOV     C,A         ; to c
		JC      USOUT
		ADI     7           ; adjust for a - f
		MOV     C,A         ; to e
		JMP     USOUT      ; GO ECHO IT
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
USTEXT: XTHL				; get string address
UTXT1: 	MOV     A,M			; get byte from it
		ORA     A			; test if eos
		JZ      UTXT2		; ok end of string
		MOV     C,A			; to c
		CALL    USOUT		; output it
		INX     H			; pointer++
		JMP     UTXT1		; jump on
UTXT2:	INX     H			; adjust for return
		XTHL				; reset return address
		RET					; go on
;
;----------------------------------------------------------------------
;		STORAGE AREA AND STACK
;----------------------------------------------------------------------
;
;
COUNT:	DS		1
CRC:	DS		1
MEMR:	DS		2
MEMW:	DS		2
;			
		DS		256,0
STACK	EQU		$
;
		END		0
;
