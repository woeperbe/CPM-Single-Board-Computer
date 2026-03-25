;
;***************************************************************
;*       UPLOAD INTEL MDS FILE TO COM FILE                     *
;*       WRITTEN BY MARC BUFFET 2026                           *
;*       PUBLIC DOMAIN SOFTWARE                                *
;***************************************************************
;
		LIST	NOEXPAND

BDOS	EQU		5
;
CONIN	EQU		1
CONOUT	EQU		2
PSTRING	EQU		9
RSTRING	EQU		10
VERSION	EQU		12
OPENF	EQU		15
CLOSEF	EQU		16
DELF	EQU		19
READS	EQU		20
WRITES	EQU		21
MAKEF	EQU		22
SETDMA	EQU		26
READR	EQU		33
WRITER	EQU		34
;
FCB		EQU		005CH
CMDLINE	EQU		0080H
;
CR		EQU		13
LF		EQU		10
;
UARTD	EQU		20H					;Data address
UARTC	EQU		21H					;Control address
UARTS	EQU		21H					;Status address
;
RTSON  	EQU 	00100111B		 	; RTS ON -  RX and TX enable DTR on
RTSOFF 	EQU 	00000111B		 	; RTS OFF -  RX and TX enable DTR on
;
;
		ORG		0100H
;				
;---------------------------------------------------------------------------
;       GET HEX INTEL MDS AND WRITE TO FILE
;---------------------------------------------------------------------------
;
GO:		LXI		H,0
		DAD		SP
		SHLD	OLDSP
		LXI		SP,STACK
		XRA		A
		STA		RECORDS
		STA		ABOVE32K
		
		CALL	PRTMSG
		DB		"HEX to COM Ver 1.1-19/03/2026",0
;
		LXI		H,CMDLINE
		MOV		A,M
		ORA		A
		JNZ		GO00
		
		CALL	PRTMSG
		DB		"No destination file ?",0
		JMP		EXIT
		
GO00:	MVI		C,DELF
		LXI		D,FCB
		CALL	BDOS
		CPI		255
		JZ		GO01
		CALL	PRTMSG
		DB		CR,LF,"Destination file deleted",0
	
GO01:	MVI		C,MAKEF
		LXI		D,FCB
		CALL	BDOS
		INR		A
		JNZ		MDS
;
		CALL	PRTMSG
		DB		CR,LF,"Unable to create file",0
		JMP		FSAV0
;			
WRTERR:	CALL	PRTMSG
		DB		CR,LF,"Unable to write to file",0
		JMP		FSAV0
;
;-----------------------------------------------------------------------
;       READ INTEL MDS OR HEX DUMP FILE FROM PORT
;-----------------------------------------------------------------------
;

MDS:  	MVI		A,RTSON
		OUT     UARTC
					
		CALL	PRTMSG
		DB		CR,LF,"Start uploading HEX file"
		DB		CR,LF,"End of file must be :00000001FF",CR,LF,0
;			
		LXI		H,BUFFER	; point to start of buffer
		SHLD	MEMR
				
;
MDS01:	CALL	CIN	 	    ; read sync byte
		ANI		7FH			; strip off msb
		CPI		':'			; should be :
		JNZ		MDS01		; Wait until so
		XRA		A			; clear crc
		STA		CRC	
		CALL	GETB		; get byte count
		STA		COUNT		; save count value
		CALL	GETW		; get address
;			
		CALL	GETB		; get record type
		CPI		1			; eof record ?
		JZ		MDS04		; ok done exit
;
MDS02:	CALL	GETB		; get one byte
		LHLD	MEMR
		MOV		M,A			; save in memory
		INX		H			; increment pointer
		SHLD	MEMR	
;		
		LXI		H,BUFFER	; Get buffer pointer
		LXI		D,128		; prepare 128 ( sector length )
		DAD		D			; Add
		LDA		MEMR		; get current buffer pointer	
		CMP		L			; compare 
		JNZ		MDS9		; not yet continue
		LDA		MEMR+1		; get high value
		CMP		H			; compare
		JNZ		MDS9		; not yet
;
		LDA		RECORDS		; get counter
		INR		A			; increment	
		STA		RECORDS		; save it back
		ORA		A
		JNZ		MDS09
		XRA		A
		INR		A
		STA		ABOVE32K
;
MDS09:	LXI		D,BUFFER	; Set DMA
		MVI		C,SETDMA
		CALL	BDOS
;	
		LXI		D,FCB		; Buffer full ( 128 bytes )
		MVI		C,WRITES	; write sequential
		CALL	BDOS		; to the open file
		INR		A			; OK ?
		JZ		WRTERR		; No error
;
		LXI		H,BUFFER	; Reset Buffer pointer
		SHLD	MEMR		; for next hit
MDS07:	MVI		M,0			; Clear the buffer
		INX		H			; bump index
		MOV		A,L			; get low address
		CPI		80H			; if 128 ?
		JNZ		MDS07		; not yet go on
				
MDS9:	LDA		COUNT		; get counter
		DCR		A			; decrement it
		STA		COUNT		; save again
		ORA		A			; test it
		JNZ		MDS02		; loop until all done
		CALL	GETB		; get checksum bytes
		LDA		CRC			; get the final checksum
		ORA		A
		JNZ		MDS03		;error exit
;
		JMP		MDS01		; get next record
;
MDS03:	CALL	PRTMSG
		DB		CR,LF,"Checksum error !",0	; error 
		JMP		FSAV0			
;
MDS04:	CALL	CIN			; get overflowing characters
		CPI		CR			; until CR
		JNZ		MDS04		; not yet
		CALL	PRTMSG		; display end message
		DB		"Upload complete.",0	; OK done  
;		
		LXI		D,BUFFER	; Get buffer
		LHLD	MEMR		; load current address
		MOV		A,H			; compare
		CMP		D			; High byte
		JNZ		MDS05		; not zero go save this record too		
		MOV		A,L			; Low byte
		CMP		E			; compare 
		JNZ		MDS05		; not equal go save this record
		JMP		MDS06		; no bytes in this record so skip write
MDS05:	LXI		D,BUFFER	; Reset DMA	
		MVI		C,SETDMA	;
		CALL	BDOS		;
;		
		LXI		D,FCB		; Buffer full ( 128 bytes )
		MVI		C,WRITES	; write sequential
		CALL	BDOS		; to the open file
		INR		A			; OK ?
		JZ		WRTERR		; No error
;			
MDS06:	MVI		C,CLOSEF	; close the
		LXI		D,FCB		; output file
		CALL	BDOS		;
		INR		A			; OK ?
		JNZ		FSAV		; yes exit
;
		CALL	PRTMSG		; No can't close the file
		DB		CR,LF,"Error closing file !",CR,LF,0
;
FSAV:	CALL	PRTMSG		; print final message
		DB		CR,LF,0		; first CR/LF
		LXI		H,0
		LXI		D,128
		LDA		RECORDS
FSAV1:	DAD		D
		DCR		A
		JZ		FSAV2
		JMP		FSAV1
FSAV2:	LDA		ABOVE32K
		ORA		A
		JZ		FSAV6
		LXI		D,8000H
		DAD		D
FSAV6:	CALL	DECOUT
		CALL	PRTMSG		; end of message
		DB		" Bytes saved.",0
FSAV0:	MVI		A,RTSON		; put RTS back to normal condition
		OUT     UARTC

EXIT:  	XRA		A			; Clear ACU
		LHLD 	OLDSP
		SPHL
		RET
;
;---------------------------------------------------------------------------
;       CHKSM RAM FROM HL THRU DE IN 16 BIT VALUE
;---------------------------------------------------------------------------
;
CHKSM:  LXI     B,0          ; save checksum on stack
		PUSH    B
;
CHKSM0: MOV     A,H          ; compare high
		CMP     D            ; with end
		JNZ     CHKSM1       ; not ok continue
		MOV     A,L          ; compare low
		CMP     E            ; With end
		JNZ     CHKSM1       ; not ok
		POP     H            ; ok get chacksum
		RET                  ; and return
;
CHKSM1: MOV     A,M          ; get byte to add
		INX     H            ; bump pointer
		XTHL                 ; exchange pointer and cs
		PUSH    D            ; save end address
		MOV     E,A          ; value to add to  de
		MVI     D,0          ; so d to zero
		DAD     D            ; 16 bit add
		POP     D            ; restore de
		XTHL                 ; get back pointer on stack
		JMP     CHKSM0       ; jump for next
;				
;---------------------------------------------------------------------------
;       GET NUMBER 0 TO 255 FROM PORT IN ACU AND UPDATE CRC
;---------------------------------------------------------------------------
;
GETB:   PUSH    B           ; save bc
		CALL    CIN         ; read first len byte
		CALL    MKBIN       ; convert digit
		RLC
		RLC
		RLC
		RLC
		MOV     B,A         ; save in b
		CALL    CIN         ; Read next character
		CALL    MKBIN
		ORA     B           ; Combine byte
		MOV     B,A         ; Save back in b
		LDA     CRC         ; Get crc
		ADD     B           ; Add it
		STA     CRC         ; Save back crc
		MOV     A,B
		POP     B           ; Restore bc
		RET               	
;---------------------------------------------------------------------------
;       MAKE BINAIRY
;---------------------------------------------------------------------------
;
MKBIN:  SUI     '0'			; remove ascii 0
		CPI     10			; Test if a-f range
		RM					; No ok return
		SUI     7			; ELse adjust it
		RET					; And return
;
;---------------------------------------------------------------------------
;       GET ADDRESS FROM PORT IN DE
;---------------------------------------------------------------------------
;
GETW:   CALL    GETB		; Get one byte
		MOV     D,A			; to d
		CALL    GETB		; get another byte
		MOV     E,A			; to e
		RET					; now de holds address
;
;----------------------------------------------------------------------
;  READ CHARACTER FROM CONSOLE WITH HANDSHAKE
;----------------------------------------------------------------------
;
CIN:	PUSH	PSW			;  Save ACU
		MVI		A,RTSON		; Select RTS ON
		OUT     UARTC		; Ok do it
		POP		PSW			; Restore PSW
;
CIN0:	IN      UARTS		; Get UART status
		ANI		00000010B	; receiver ready?
		JZ		CIN0		; No wait until character recieved
		IN 		UARTD		; Get it now
		CPI		EXIT		; Exit program
;
		PUSH	PSW			; save ACU
		MVI		A,RTSOFF	; RTS off
		OUT     UARTC		; do it
		POP		PSW			; restore ACU
		RET					; and return
;
;------------------------------------------------------------------------------
;       CHARACTER  TO CONSOLE
;------------------------------------------------------------------------------
;
USOUT:	PUSH	B			; To be sure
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
PRTMSG: XTHL				; get string address
UTXT01: MOV     A,M			; get byte from it
		ORA     A			; test if eos
		JZ      UTXT02		; ok end of string
		MOV     C,A			; to c
		CALL    USOUT		; output it
		INX     H			; pointer++
		JMP     UTXT01		; Jump on
UTXT02: INX     H			; Adjust for return
		XTHL				; Reset return address
		RET					; go on

;-----------------------------------------------------------------------
; ** BINAIR TO ASCII  5 DIGITS IN HL
;-----------------------------------------------------------------------
;
DECOUT:	MVI		B,80H		; flag to no print
		LXI		D,-10000	; setup 10000
		CALL	DECNO		; see how many
		LXI		D,-1000		; setup 1000
		CALL	DECNO		; see howmany
		LXI		D,-100		; setup 100
		CALL	DECNO		; see how many
		LXI		D,-10		; setup 10
		CALL	DECNO		; see howmany
		MVI		B,0			; clear inhibit print flag
		LXI		D,-1		; setup 1
DECNO:	INR		B			; see howmany
		DAD		D			; substract it
		JC		DECNO		; carry ?
		DCR		B			; yes adjust count
		XCHG				; to de
		XRA		A			; clear carry clear acu
		SUB		L			; substarct l
		MOV		L,A			; save l
		MVI		A,0			; save carry but a to 0
		SBB		H			; substract h
		MOV		H,A			; save h
		XCHG				; back to hl
		DAD		D			; readd
		MOV		A,B			; get no print flag
		CPI		80H			; still set
		RZ					; yes then return
		MOV		A,B			; get flag
		ANI		7FH			; mask out flag
		ORI		'0'			; make ascii  
		PUSH	H			; save hl
		MOV		C,A	
		CALL	USOUT		; echo it
		POP		H			; restore hl
		MVI		B,0			; disable flag now
		RET	
;
;
;----------------------------------------------------------------------
;		STORAGE AREA AND STACK
;----------------------------------------------------------------------
;
;
COUNT:			DS		1,0
CRC:			DS		1,0
MEMR:			DS		2,0
RECORDS:		DS		1,0
ABOVE32K:		DS		1,0
OLDSP:			DS		2,0
;
				DS		(($ & 0FF00H) + 256) - $,0
				
BUFFER:			DS		128
;
				DS		64
STACK			EQU		$

;
				END		0
;			