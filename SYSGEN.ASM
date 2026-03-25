;
;
;    SYSTEM BOOT SECTOR FOR TRACK 0 SECTOR 1
;
;			AT 0180 ROUTINE TO WRITE SYSTEM TO FLOPPY DISK
;

				ORG		0100H
;
BIOS			EQU		0F000H+3					; Where bios is
;
CONIN			EQU		BIOS+6						; Bios CONSOLE In
CONOUT			EQU		BIOS+9	
SETHOM			EQU		BIOS+21
SETDSK			EQU		BIOS+24
SETTRK			EQU		BIOS+27
SETSEC			EQU		BIOS+30
SETDMA			EQU		BIOS+33
READ			EQU		BIOS+36
WRITE			EQU		BIOS+39
;
LOADTABLE		EQU		BIOS+48
MOVESYS			EQU		BIOS+51
PRTMSG			EQU		BIOS+54
LOCATION		EQU		BIOS+60
;
;
TPA				EQU		0100H
;
SECTORS_TRACK	EQU		28
;
DEFDSK			EQU		4
;
; ------------------------------------------------------------------------------
;  BOOT LOADER SECTOR
;-------------------------------------------------------------------------------
;
LOADCPM:		JMP		WRITEBOOT0					; Jump to sysgen code
				CPI		0							; Full BDOS and CCP load
				JZ		LOADCPM7					; Yes do full load
LOADCPM6:		LXI		H,CCPEND					; modify instruction to stop at end of CCP
				SHLD	LOADCPM2+1					; into the LXI	D,xxxx instruction
;				
LOADCPM7:		LXI		H,CCP						; point to CCP start modified by sysgen
				SHLD	MEMORY						; store for later
;		
				LXI		SP,TPA						; Stack pointer to first page
				LXI		B,0							; Select disk A
				CALL	SETDSK						; do it
				MVI		A,2							; start after boot sector
				STA		SECTOR						; save it
				MVI		A,0							; start at track 0
				STA		TRACK						; save it
LOADCPM0:		LDA		TRACK						; load track	
				MOV		C,A							; to C
				CALL	SETTRK						; go set it
				LDA		SECTOR						; load sector	
				MOV		C,A							; to C
				CALL	SETSEC						; go set it
				LHLD	MEMORY						; Get RAM address
				MOV		C,L							; move to BC
				MOV		B,H
				CALL	SETDMA						; go set it
				CALL	READ						; Read the system sector
;													; Ignore error
				LHLD	MEMORY						; get memory address		
				LXI		B,128						; add 128 bytes
				DAD		B							; to prepare
				SHLD	MEMORY						; for next sector
LOADCPM2:		LXI		D,BDOSEND					; Get BDOS end
				MOV		A,D							; prepare High address
				CMP		H							; compare		
				JNZ		LOADCPM1					; no continue
				MOV		A,E							; prepare low address
				CMP		L							; compare
				JNZ		LOADCPM1					; not yet continue
				CALL	LOADTABLE					; prepare DPB in RAM	
				LDA		DEFDSK						; GEet current disk
				ANI		0FH							; Get disk only mask out User
				MOV		C,A							; to C
LOADCPM8:		JMP		CCP							; Go start CP/M 2.2 ( jump modified by sysgen )
LOADCPM1:		LDA		SECTOR						; Get sector
				INR		A							; increment
				STA		SECTOR						; save back
				CPI		SECTORS_TRACK+1				; end of track ?
				JNZ		LOADCPM0					; no continue on this track
				LDA		TRACK						; get track	
				INR		A							; increment it
				STA		TRACK						; save back
				MVI		A,1							; and reset sector counter 
				STA		SECTOR						; to 1
				JMP		LOADCPM0					; continue the job
;


				ORG		TPA+128-2
;
				DB		055H,0AAH					;	Boot sector signature

;
;	WRITE SYSTEM ROUTINE BDOS AND CCP MUST BE CLEAN IN RAM AT CORRECT PLACE
;
				ORG		TPA+128
;			
MEMORY:			DS		2,0
TRACK:			DS		1,0
SECTOR:			DS		1,0
;
WRITEBOOT0:		LXI		SP,STACK					; set stack
				CALL	LOCATION					; Get CPM locations	
				PUSH	B							; save B to stack
				POP		H							; get it back in HL
				SHLD	CCP							; save it
				SHLD	LOADCPM7+1					; modify the bootloader
				SHLD	LOADCPM8+1					;
				PUSH	D							; save 
				LXI		D,4096
				DAD		D
				SHLD	CCPEND
				SHLD	LOADCPM6+1
				POP		H
				SHLD	BDOS
				LXI		D,4096-128
				DAD		D
				SHLD	BDOSEND
				SHLD	LOADCPM2+1
							
				CALL	PRTMSG							; print signon
				DB		"BOOT Disk Creation Tool Ver 3.0.0",0DH,0AH
				DB		"Select (E)nhanced/(S)tandard :",0
				CALL	CONIN							; Sure ?
				MOV		C,A
				CALL	CONOUT
				PUSH	PSW
;
				CALL	PRTMSG							; print signon
				DB		0DH,0AH,"Are you sure (Y/N) :",0
				CALL	CONIN							; Sure ?
				PUSH	PSW
				MOV		C,A
				CALL	CONOUT
				POP		PSW
				ANI		05FH
				CPI		'Y'
				JNZ		BIOS							; no exit
;
				POP		PSW
				CPI		'S'
				JZ		WRITEBOOT2
				JMP		WRITEBOOT4
;
WRITEBOOT2:		CALL	PRTMSG							; Start transfer
				DB		0DH,0AH,"Loading Standard CP/M",0
				MVI		B,1								; Enhanced system
				MVI		C,0								; BDOS and CCP
				CALL	MOVESYS	
				JMP		WRITEBOOT3
;				
WRITEBOOT4:		CALL	PRTMSG							; Start transfer
				DB		0DH,0AH,"Loading Enhanced CP/M",0
				MVI		B,0								; Enhanced system
				MVI		C,0								; BDOS and CCP
				CALL	MOVESYS							; Move it
;	
WRITEBOOT3:		CALL	PRTMSG							; Start transfer
				DB		0DH,0AH,"Writing boot sector",0
				LXI		H,LOADCPM						; first adjust bootloader
				MVI		A,0								; erase first jump to here 
				MOV		M,A								; instruction
				INX		H								; to 3
				MOV		M,A								; NOP
				INX		H								;
				MOV		M,A								;
				LXI		B,0								; Select disk A
				CALL	SETDSK							; Do it
				CALL	SETHOM							; Home the drive
				LXI		B,0100H							; Boot sector buffer
				CALL	SETDMA							; set DMA
				LXI		B,0								; Track 0
				CALL	SETTRK							; set it
				LXI		B,1								; sector 1
				CALL	SETSEC							; set it
				CALL	WRITE							; write the boot sector
				CPI		0								; OK ?
				JNZ		WRITERROR						; no write error
				JMP		WRITEBOOT						; continue with CCP and BDOS
WRITERROR:		CALL	PRTMSG
				DB		0DH,0AH,"Error writing bootsector",0DH,0AH,0
				LXI		B,0
				LHLD	CCP
				PCHL
;
WRITEBOOT:		CALL	PRTMSG							; display it is done
				DB		0DH,0AH,"Writing CCP and BDOS",0
				LHLD	CCP								; Exactly like boot sector 
				SHLD	MEMORY							; but write in place of read
;		
WRITECPM:		LXI		SP,STACK
				LXI		B,0
				CALL	SETDSK
				MVI		A,2
				STA		SECTOR
				MVI		A,0	
				STA		TRACK
WRITECPM0:		LDA		TRACK
				MOV		C,A
				MVI		B,0
				CALL	SETTRK
				LDA		SECTOR
				MOV		C,A
				MVI		B,0
				CALL	SETSEC
				LHLD	MEMORY
				MOV		C,L
				MOV		B,H
				CALL	SETDMA
				CALL	WRITE
				CPI		0
				JNZ		WRITERROR
;
				LHLD	MEMORY
				LXI		B,128
				DAD		B
				SHLD	MEMORY
				LHLD	BDOSEND
				XCHG	
				LHLD	MEMORY
				MOV		A,D
				CMP		H
				JNZ		WRITECPM1
				MOV		A,E
				CMP		L
				JNZ		WRITECPM1
;
				CALL	PRTMSG
				DB		0DH,0AH,"System transferred",0
				
WRITECCP9:		LXI		B,0
				JMP		BIOS
				
WRITECPM1:		LDA		SECTOR
				INR		A
				STA		SECTOR
				CPI		SECTORS_TRACK+1
				JNZ		WRITECPM0
				LDA		TRACK
				INR		A
				STA		TRACK
				MVI		A,1
				STA		SECTOR
				JMP		WRITECPM0
;
CCP				DS		2
CCPEND			DS		2
;
BDOS			DS		2
BDOSEND			DS		2
;
				DS		64,0
STACK			EQU		$				

				END		0
				
				
				
				
				