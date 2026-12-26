	;; Cathy's Program - to produce music on your ZX81. Taken from
	;; Toni Baker "Mastering Machine Code on Your ZX81", Chapter 12,
	;; page 110
	;;
	;; Comment figures in brackets are timings (in T states) 

	;; Select 4K (OLDROM) or 8K ROM
OLDROM:	equ 0x01
	
	;; ROM references
	if OLDROM=1
KTABLE:	equ 0x006C
	else			; (or 0x006C)
KSCAN:	equ 0x02BB
FINDCHR: equ 0x07BD
KTABLE:	equ 0x007E		; (or 0x006C)
	endif

	;; Start of contents of REM statement at beginning of BASIC
	;; program space
	;; POKE 16403,10 (to avoid listing line 10)
	if OLDROM=1
	org 0x402B
	else
	org 0x4082 		
	endif
		
	;; For example, check timing of C above middle C
	;;   Mic is high for 2,489 + 12 + 12 + 10 + 10 + 11 = 2,544 T statesd
	;;   Mic is low for 698 + 23 + 370 + 11 + 2,489 + 11 = 3,602 T states
	;;   => wave length of 1.9 ms (529 Hz) compared to target of 524 Hz
	;;
	;; Middle C high = 988 T states , low = 2,213 T states
	;; 
	;; Loop-up table for notes
NOTES: 	db 0x9B, 0x89, 0x73, 0x69
	db 0x00, 0x93, 0x7E, 0x00, 0x5E
	db 0x00, 0x3B, 0x31, 0x28, 0x24
	db 0x00, 0x00, 0x36, 0x2C, 0x00
	db 0x00, 0x00, 0x0F, 0x16, 0x1E
	db 0x00, 0x0A, 0x0C, 0x12, 0x1A
	db 0x00, 0x00, 0x00, 0x41, 0x4C
	db 0x00, 0x38, 0x3C, 0x46, 0x53

	;; Subroutine to create a precise-length pause
	;;
	;; Timing:
	;;   16*(B-1)+ 25 T states
	;; 
	;; On entry:
	;;   B - length of pause
	;;
	;; On exit:
	;;   A - 0
PAUSE:	ld a,b			; (4) 
HOLD:	dec a			; (4)
	jr nz, HOLD		; (12/7)

	ret			; (10)

START:	call KSCAN		; (12 + 729) Wait until a key is pressed
	ld b,h			; (4)
	ld c,l			; (4)
	ld d,c			; (4)
	inc d			; (4)
	jr z, START		; (12/7) *** BUG : Was NZ ***

	;; Check for Shift-Zero
	call CHK_ESC		; (12 + 47)
	ret z			; (11/5)
	
	call FINDCHR		; (12 + 235 -- 515) Find which key is
				;   being pressed
	ld de, NOTES-KTABLE	; (10)
	add hl, de		; (11)
	ld b,(hl)		; (7) Select note
	xor a			; (4)
	cp b			; (4) Check that this note is
	jr z,START		; (12/7) Not a "pause"

	;; Play this note
	in a, (0xFE)		; (11) Mic signal low
	call PAUSE		; (17 + 16*(B-1)+ 25)
	out (0xFF), a		; (11) Mic signal high
	call PAUSE		; (17 + 16*(B-1)+ 25)
	jr START		; (12) Go round loop again

CHK_ESC:
	and a			; (4)
	ld hl,0xFCEF		; (10)
	sbc hl,bc		; (15)
	ld a,h			; (4)
	or l			; (4)
	ret			; (10)
	
	;; Local copies of keyboard handling routines are needed for the
	;; 4K ROM and are included below. For the 8K ROM, these routines
	;; exist in an accessible form in the ROM
	if OLDROM=1

	;; Timing is 729 T states
KSCAN:	ld hl, 0xFFFF		; Initially, assume no keys pressed

	ld bc, 0xFEFE		; Address bottom-left half-row
	in a,(c)
	or 0x01			; Ignore Shift (for first half-row only)
KS_LOOP:
	;; Record if key pressed in current half-row
	or 0xE0			; Mask off upper three bits
	ld d,a			; Backup value to D
	cpl			; For bits 0--4, 0=not pressed and 1=pressed
	cp 0x01			; Check for A=0 (no key pressed)
	sbc a,a			; A = 0 (key)/ A = FF (no key)
	or b			; A = half-row identifier (key)/ A = FF
				; (no key)
	and l			; Update L to include half-row information
	ld l,a			; if key pressed

	;; Record key position within half-row
	ld a,h			; Store location (in half-row) of key(s)
	and d			; pressed
	ld h,a

	; Advance to next half-row
	rlc b			
	in a,(c)
	jr c, KS_LOOP		; Repeat if not done

	;; Capture Shift status into H (last scan is repeat of
	;; bottom-left half-row)
	rra
	rl h

	ret			; Done

FINDCHR:
	ld d,0x00
	sra b
	sbc a,a
	or 0x26
	ld l,0x05
	sub l
FC_LOOP:
	add a,l
	scf
	rr c
	jr c,FC_LOOP
	inc c
	ret nz
	ld c,b
	dec l
	ld l,0x01
	jr nz, FC_LOOP
	ld hl, KTABLE-1
	ld e,a
	add hl, de
	ret

	endif
END:	
