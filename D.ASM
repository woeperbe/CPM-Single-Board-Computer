
CR			EQU		13
LF			EQU		10
;
BIOS		EQU		0
BDOS		EQU		5
;
DEFFCB		EQU		05CH
PARAM2		EQU		PARAM2


			ORG		0100H


			LXI 	H,0
			DAD 	SP
			SHLD 	OLDSP
			LXI 	SP,OLDSP
			LDA 	PARAM2
			STA 	SHHIDDEN
			SUB 	A
			STA 	STORE01
			STA 	FLAG00
			MVI 	C,12
			CALL 	BDOS
			SHLD 	STORE04
			MOV 	A,L
			ORA 	A
			JZ 		L0002
			MVI 	E,255
			MVI 	C,' '
			CALL 	BDOS
			STA 	STORE01
			LDA 	STORE05
			ORA 	A
			JZ 		L0002
			LXI 	D,STRNG2
			MVI 	C,9
			CALL 	BDOS
			LDA 	STORE01
			CPI 	10
			JC 		L0003
			MVI 	A,'1'
			CALL 	CHROUT
			LDA 	STORE01
			SUI 	10
L0003:  	ADI 	'0'
			CALL 	CHROUT
			LXI 	D,STRNG3
			MVI 	C,9
			CALL 	BDOS
			MVI 	A,1
			STA 	FLAG00
L0002:  	LXI 	H,DEFFCB
			MOV 	A,M
			ORA 	A
			JNZ 	L0005
			MVI 	C,25
			CALL 	BDOS
			INR 	A
			STA 	DEFFCB
L0005:  	ADI 	'@'
			STA 	STRNG5
			LXI 	H,DEFFCB+1				; Point to FCB  filename to show
			MOV 	A,M						; Get first byte	
			CPI 	' '						; Not present ?
			JNZ 	L0006					; Yes continue
			MVI 	B,11					; else fil
L0007:  	MVI 	M,'?'					; complete filername 
			INX 	H						; with ?
			DCR 	B						;counter of 11 bytes
			JNZ 	L0007					; loop until all done
L0006:  	MVI 	A,'?'
			STA 	0068H
			LDA 	DEFFCB
			DCR 	A
			MOV 	E,A
			MVI 	C,14
			CALL 	BDOS
			SUB 	A
			STA 	DEFFCB
			LDA 	STORE04
			ORA 	A
			JZ 		L0008
			MVI 	C,31
			CALL 	BDOS
			INX 	H
			INX 	H
			MOV 	A,M
			STA 	FLAG01
			INX 	H
			MOV 	A,M
			STA 	FLAG02
			INX 	H
			INX 	H
			MOV 	E,M
			INX 	H
			MOV 	D,M
			XCHG
			SHLD 	FLAG03
			XCHG
			INX 	H	
			MOV 	E,M
			INX 	H
			MOV 	D,M
			XCHG
			SHLD 	FLAG05
			JMP 	L0009
L0008:  	LHLD 	BDOS+1
			MVI 	L,3BH
			MOV 	E,M
			MVI 	D,0
			PUSH 	D
			INX 	H
			MOV 	A,M
			STA 	FLAG01
			INX 	H	
			MOV 	A,M
			STA 	FLAG02
			INX 	H
			MOV 	E,M
			MVI 	D,0
			XCHG
			SHLD 	FLAG03
			POP 	H
			SHLD 	FLAG05
L0009:  	INX 	H
			DAD 	H
			LXI 	D,STORE07
			DAD 	D
			SHLD 	FLAG09
			SHLD 	FLAG11
			XCHG
			LHLD 	BDOS+1
			MOV 	A,E
			SUB 	L
			MOV 	A,D
			SBB 	H
			JNC 	L0010
			MVI 	C,17
			LXI 	D,DEFFCB
			CALL 	BDOS
			INR 	A
			JNZ 	L0011
L0018: 		LXI 	D,STRNG1
			LDA 	STORE05
			ORA 	A
			JNZ 	L0012
			CALL 	L0013
STRNG0:		DB		'NO FILE$'
STRNG1:		DB		'File not found.$'
STRNG2:		DB 		'Directory for user $'
STRNG3:		DB		':',CR,LF,'$'

L0016:  	MVI 	C,18
			LXI 	D,DEFFCB
			CALL 	BDOS
			INR 	A
			JZ 		L0014
L0011:  	DCR 	A
			ANI 	3
			ADD 	A
			ADD 	A
			ADD 	A
			ADD 	A
			ADD 	A
			LXI 	H,0081H
			ADD 	L
			ADI 	9
			MOV 	L,A
			LDA 	SHHIDDEN
			CPI 	'S'
			JZ 		L0015
			MOV 	A,M
			ANI 	80H
			JNZ 	L0016
L0015:  	MOV 	A,L
			SUI 	10
			MOV 	L,A
			LDA 	STORE01
			CMP 	M
			JNZ 	L0016
			INX 	H
			XCHG
			LHLD 	FLAG11
			MVI 	B,12
L0017:  	LDAX 	D
			ANI 	7FH
			MOV 	M,A
			INX 	D
			INX 	H
			DCR 	B
			JNZ 	L0017
			INX 	D
			INX 	D
			LDAX 	D
			MOV 	M,A
			INX 	H
			SHLD 	FLAG11
			XCHG
			LHLD 	FLAG13
			INX 	H
			SHLD 	FLAG13
			LXI 	H,13
			DAD 	D
			XCHG
			LHLD 	BDOS+1
			MOV 	A,E
			SUB 	L
			MOV 	A,D
			SBB 	H
			JC 		L0016
L0010:  	CALL 	L0013
STRNG4:		DB		'Out of memory.',CR,LF,'$'

L0014:  	LHLD 	FLAG13
			MOV 	A,L
			ORA 	H
			JZ 		L0018
			PUSH 	H
			LHLD 	FLAG09
			XCHG
			LXI 	H,STORE07
			LXI 	B,13
L0019:  	MOV 	M,E
			INX 	H
			MOV 	M,D
			INX 	H
			XCHG
			DAD 	B
			XCHG
			XTHL
			DCX 	H
			MOV 	A,L
			ORA 	H
			XTHL
			JNZ 	L0019
			POP 	H
			LHLD 	FLAG13
			SHLD 	FLAG15
			DCX 	H
			MOV 	A,L
			ORA 	H
			JZ 		L0020
			LHLD 	FLAG15
L0026:  	ORA 	A
			MOV 	A,H
			RAR
			MOV 	H,A
			MOV 	A,L
			RAR
			MOV 	L,A
			ORA 	H
			JZ 		L0020
			MOV 	A,L
			ORI 	1
			MOV 	L,A
			SHLD 	FLAG26
			INX 	H
L0025:  	SHLD 	FLAG20
			XCHG
			LHLD 	FLAG26
			MOV 	A,E
			SUB 	L
			MOV 	L,A
			MOV 	A,D
			SBB 	H
			MOV 	H,A
L0024:  	SHLD	FLAG22
			XCHG
			LHLD	FLAG26
			DAD 	D
			SHLD	FLAG24
			MVI 	A,12
			CALL	L0021
			JP 		L0022
			LHLD 	FLAG22
			XCHG
			LHLD 	FLAG24
			CALL 	L0023
			LHLD 	FLAG22
			XCHG
			LHLD 	FLAG26
			MOV 	A,E
			SUB 	L
			MOV 	L,A
			MOV 	A,D
			SBB 	H
			MOV 	H,A
			JM 		L0022
			ORA		L
			JZ 		L0022
			JMP 	L0024
L0022:  	LHLD 	FLAG15
			XCHG
			LHLD 	FLAG20
			INX		H
			MOV 	A,E
			SUB 	L
			MOV 	A,D
			SBB 	H
			JP 		L0025
			LHLD 	FLAG26
			JMP 	L0026
L0020:  	LXI 	H,STORE07
			SHLD 	FLAG11
			MVI 	C,4
			LXI 	H,0
			SHLD	FLAG07
			SHLD 	FLAG18
L0031:  	LHLD 	FLAG13
			DCX 	H
			MOV 	A,L
			ORA 	H
			JZ 		L0027
			PUSH 	B
			MVI 	C,11
			CALL 	BDOS
			ORA 	A
			JZ 		L0028
			JMP 	EXIT
L0028:  	LHLD 	FLAG11
			MVI 	A,11
			CALL	L0030
			POP 	B
			JNZ 	L0027
			INX 	H
			INX 	H
			SHLD 	FLAG11
			LHLD 	FLAG13
			DCX 	H
			SHLD 	FLAG13
			JMP 	L0031
L0048:  	PCHL
L0027: 		LHLD 	FLAG11
			MOV 	E,M
			INX 	H
			MOV 	D,M
			INX 	H
			SHLD 	FLAG11
			XCHG
			MVI 	B,8
			CALL 	L0032
			MVI 	A,' '
			CALL 	CHROUT
			MVI 	B,3
			CALL 	L0032
			MOV 	E,M
			MVI 	D,0
			INX 	H
			MOV 	A,M
			XCHG
			DAD 	H
			DAD 	H
			DAD 	H
			DAD 	H
			XCHG
			LXI 	H,FLAG02
			ADD 	M
			RRC
			RRC
			RRC
			ANI 	1FH
			MOV 	L,A
			MVI 	H,0
			DAD 	D
			LDA 	FLAG02
			RRC
			RRC
			RRC
			ANI 	1FH
			CMA
			ANA 	L
			MOV 	L,A
			XCHG
			LHLD 	FLAG07
			DAD 	D
			SHLD 	FLAG07
			LHLD 	FLAG18
			INX H
			SHLD 	FLAG18
			XCHG
			CALL 	BINDEC
			MVI		A,'k'
			CALL 	CHROUT
			LHLD 	FLAG13
			DCX 	H
			MOV 	A,L
			ORA 	H
			JZ 		BINDEC4
			SHLD 	FLAG13
			DCR 	C
			PUSH 	PSW
			CNZ 	L0035
			POP 	PSW
			CZ 		L0036
			JMP 	L0031
;
;    Binair HL to decimal ascii output
;
BINDEC: 	SUB 	A
			STA		STORE06
			LXI		D,-1000
			CALL 	BINDEC0
			LXI 	D,-100
			CALL 	BINDEC0
			LXI 	D,-10
			CALL 	BINDEC0
			MVI 	A,'0'
			ADD 	L
			JMP 	CHROUT
BINDEC0:  	MVI 	B,'0'
BINDEC1:  	PUSH 	H
			DAD 	D
			JNC 	BINDEC2
			POP 	PSW
			INR 	B
			JMP 	BINDEC1
BINDEC2: 	POP 	H
			MOV 	A,B
			CPI 	'0'
			JNZ 	BINDEC3
			LDA 	STORE06
			ORA 	A
			MVI 	A,'0'
			JNZ		CHROUT
			LDA 	BOOL00
			ORA 	A
			RZ
			JMP 	L0041
BINDEC3:  	STA 	STORE06
			JMP 	CHROUT

;
; Output info line at end
;
BINDEC4:  	XRA 	A
			STA 	BOOL00
			CALL 	L0036
			LXI 	D,STRNG5
			MVI 	C,9
			CALL	BDOS
			LHLD	FLAG07
			CALL 	BINDEC
			LXI 	D,STRNG6
			MVI 	C,9
			CALL 	BDOS
			LHLD 	FLAG18
			CALL 	BINDEC
			LXI		D,STRNG7
			MVI 	C,9
			CALL 	BDOS
BINDEC5:  	MVI 	C,1BH
			CALL 	BDOS
			XCHG
			LHLD 	FLAG03
			INX 	H
			LXI 	B,0
BINDEC6:  	PUSH 	D
			LDAX 	D
			MVI 	E,8
BINDEC7:  	RAL
			JC 		BINDEC8
			INX 	B
BINDEC8:  	MOV 	D,A
			DCX 	H
			MOV 	A,L
			ORA 	H
			JZ 		BINDEC9
			MOV 	A,D
			DCR 	E
			JNZ 	BINDEC7
			POP 	D
			INX 	D
			JMP 	BINDEC6
BINDEC9: 	MOV 	L,C
			MOV 	H,B
			LDA 	FLAG01
			SUI 	3
			JZ 		BINDECB
BINDECA:  	DAD 	H
			DCR 	A
			JNZ 	BINDECA
BINDECB:  	CALL 	BINDEC
			LXI 	D,STRNG8
			MVI 	C,9
			CALL 	BDOS
			JMP 	EXIT
;			
;			
;
STRNG5:		DB		' : Total $'
STRNG6:		DB		'k in $'
STRNG7:		DB		' files and $'
STRNG8:		DB		'k free.$'

L0035:  	CALL 	L0041
			MVI 	A,3AH
			CALL 	CHROUT
L0041:  	MVI 	A,20H
;
; Character OUT via BDOS
;
CHROUT:  	PUSH 	B
			PUSH 	D
			PUSH 	H
			MOV 	E,A
			MVI 	C,2
			CALL 	BDOS
			POP 	H
			POP 	D
			POP 	B
			RET
;
; Ouput string in HL  Count in B
;
L0032:  	MOV 	A,M
			CALL 	CHROUT
			INX 	H
			DCR 	B
			JNZ 	L0032
			RET
;
;
;
L0050:  	LHLD 	BIOS+1
			MVI 	L,9
			CALL 	L0048
			ANI 	7FH
			RET
L0036:  	LDA 	FLAG00
			INR 	A
			CPI 	17H
			JC 		L0049
			LXI 	D,STRNG9
			MVI		C,9
			CALL 	BDOS
			CALL 	L0050
			SUB 	A
L0049:  	STA 	FLAG00
			MVI 	A,CR
			CALL 	CHROUT
			MVI 	A,LF
			CALL 	CHROUT
			MVI 	C,4
			RET

STRNG9:		DB		CR,LF,'(Strike any key to continue)$'

L0030:  	PUSH 	H
			MOV 	E,M
			INX 	H
			MOV 	D,M
			INX 	H
			MOV 	C,M
			INX 	H
			MOV 	B,M
			XCHG
			MOV		E,A
L0052:  	LDAX 	B
			CMP 	M
			INX 	H
			INX 	B
			JNZ 	L0051
			DCR 	E
			JNZ		L0052
L0051:  	POP 	H
			RET
			
			
L0023:  	LXI 	B,STORE05
			DAD 	H
			DAD 	B
			XCHG
			DAD 	H
			DAD 	B
			MOV 	C,M
			LDAX 	D
			XCHG
			MOV 	M,C
			STAX 	D
			INX 	H
			INX 	D
			MOV 	C,M
			LDAX 	D
			XCHG
			MOV 	M,C
			STAX 	D
			RET



			
L0021:  	LXI 	B,STORE05
			DAD 	H
			DAD 	B
			XCHG
			DAD 	H
			DAD 	B
			XCHG	
			MOV 	C,M
			INX 	H
			MOV 	B,M
			XCHG
			MOV 	E,M
			INX 	H
			MOV 	D,M
			XCHG
			MOV 	E,A
L0053:  	LDAX 	B
			CMP 	M
			INX 	B
			INX 	H
			RNZ
			DCR 	E
			JNZ 	L0053
			RET


L0013:  	POP 	D

L0012:  	MVI 	C,09H
			CALL 	BDOS
			CALL 	L0036
			LXI 	D,STRNG5
			MVI 	C,9
			CALL 	BDOS
			XRA 	A
			STA 	BOOL00
			JMP 	BINDEC5
;			
;			
EXIT:  		LHLD 	OLDSP
			SPHL
			RET

FLAG20:		DB		0
FLAG21:		DB		0
FLAG22:		DB		0
FLAG23:		DB		0
FLAG24:		DB		0
FLAG25:		DB		0
FLAG26:		DB		0
FLAG27:		DB		0
			
FLAG01:		DB		0
FLAG02:		DB		0
FLAG03:		DB		0
FLAG04:		DB		0
FLAG05:		DB		0
FLAG06:		DB		0
FLAG07:		DB		0
FLAG08:		DB		0
			
			
FLAG18:		DB		0
FLAG19:		DB		0
FLAG00:		DB		0
FLAG09:		DB		0
FLAG10:		DB		0
FLAG11:		DB		0
FLAG12:		DB		0
FLAG13:		DB		0
FLAG14:		DB		0
FLAG15:		DB		0
FLAG16:		DB		0
FLAG17:		DB		0

BOOL00:		DB		255
BOOL01:		DB		128
;
			DS		27,0
			DB		01AH
			DS		33,0

OLDSP		EQU		$

			DW		0
SHHIDDEN:	DB		0
STORE01:	DB		0
STORE02:	DB		0
STORE03:	DB		0
STORE04:	DB		0
STORE05:	DB		0
STORE06:	DB		0
STORE07:	DB		0
STORE08:	DB		0
STORE09:	DB		0
STORE10:	DB		0
STORE11:	DB		0
STORE12:	DB		0

			
			END		0
			
			