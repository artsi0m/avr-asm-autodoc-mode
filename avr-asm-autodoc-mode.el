;;;; License
;;     Copyright (C) 2003  Eric Marsden, Luke Gorrie, Helmut Eller
;;     Copyright (C) 2004,2005,2006  Luke Gorrie, Helmut Eller
;;     Copyright (C) 2006 Cory Cross
;;
;;     This program is free software; you can redistribute it and/or
;;     modify it under the terms of the GNU General Public License as
;;     published by the Free Software Foundation; either version 2 of
;;     the License, or (at your option) any later version.
;;     
;;     This program is distributed in the hope that it will be useful,
;;     but WITHOUT ANY WARRANTY; without even the implied warranty of
;;     MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;;     GNU General Public License for more details.
;;     
;;     You should have received a copy of the GNU General Public
;;     License along with this program; if not, write to the Free
;;     Software Foundation, Inc., 59 Temple Place - Suite 330, Boston,
;;     MA 02111-1307, USA.

;;;;Modified from slime.el starting from line 5448

(defvar avr-asm-autodoc-mode nil
  "*When non-nil, print documentation about symbols as the point moves.")

(defvar avr-asm-autodoc-cache nil
  "Cache variable for when `avr-asm-autodoc-cache-type' is 'last'.
The value is (SYMBOL-NAME . DOCUMENTATION).")

(defvar avr-asm-info nil "list of (ASM-COMMAND-STRING SHORT-DESCRIPTION LONG-DESCRIPTION); LONG-DESCRIPTION is optional")

(setq avr-asm-info '(("add" "add Rd, Rr; Rd <- Rd + Rr; Add without Carry Z,C,N,V,S,H 1")
		     ("adc" "adc Rd, Rr; Rd <-  Rd + Rr + C; Add with Carry Z,C,N,V,S,H 1")
		     ("adiw" "adiw Rd, K; Rd+1:Rd <- Rd+1:Rd + K; Add immediate to word Z,C,N,V,S 2")
		     ("sub" "sub Rd, Rr; Rd <- Rd - Rr; Subtract without Carry Z,C,N,V,S,H 1")
		     ("subi" "subi Rd, K; Rd <- Rd - K; Subtract Immediate Z,C,N,V,S,H 1")
		     ("sbc" "sbc Rd, Rr; Rd <- Rd - Rr - C; Subtract with Carry Z,C,N,V,S,H 1")
		     ("sbci" "sbci Rd, K; Rd <- Rd - K - C; Subtract Immediate with Carry Z,C,N,V,S,H 1")
		     ("and" "and Rd, Rr; Rd <- Rd . Rr; Logical AND Z,N,V,S 1")
		     ("andi" "andi Rd, K; Rd <- Rd . K; Logical AND with Immediate Z,N,V,S 1")
		     ("or" "or Rd, Rr; Rd <- Rd v Rr; Logical OR Z,N,V,S 1")
		     ("ori" "ori Rd, K; Rd <- Rd v K; Logical OR with Immediate Z,N,V,S 1")
		     ("eor" "eor Rd, Rr; Rd <- Rd (+) Rr; Exclusive OR Z,N,V,S 1")
		     ("com" "com Rd; Rd <- $FF - Rd; One's Complement Z,C,N,V,S 1")
		     ("neg" "neg Rd; Rd <- $00 - Rd; Two's Complement Z,C,N,V,S,H 1")
		     ("sbr" "sbr Rd, K; Rd <- Rd v K; Set Bit(s) in Register Z,N,V,S 1")
		     ("cbr" "cbr Rd, K; Rd <- Rd . ($FF - K); Clear Bit(s) in Register Z,N,V,S 1")
		     ("inc" "inc Rd; Rd <- Rd + 1; Increment Z,N,V,S 1")
		     ("dec" "dec Rd; Rd <- Rd - 1; Decrement Z,N,V,S 1")
		     ("tst" "tst Rd; Rd <- Rd . Rd; Test for Zero or Minus Z,N,V,S 1")
		     ("clr" "clr Rd; Rd <- Rd (+) Rd; Clear Register Z,N,V,S 1")
		     ("set" "set Rd; Rd <- $FF; Set Register Z,N,V,S 1")
		     ("mul" "mul Rd, Rr; R1:R0 <- Rd x Rr (UU); Multiply unsigned Z,C 2")
		     ("muls" "muls Rd, Rr; R1:R0 <- Rd x Rr (SS); Multiply Signed Z,C 2")
		     ("mulsu" "mulsu Rd, Rr; R1:R0 <- Rd x Rr (SU); Multiply Signed with Unsigned Z,C 2")
		     ("fmul" "fmul Rd, Rr; R1:R0 <- (Rd x Rr)<<1 (UU); Fractional Multiply unsigned Z,C 2")
		     ("fmuls" "fmuls Rd, Rr; R1:R0 <- (Rd x Rr)<<1 (SS); Fractional Multiply Signed Z,C 2")
		     ("fmulsu" "fmulsu Rd, Rr; R1:R0 <- (Rd x Rr)<<1 (SU); Fractional Multiply Signed with Unsigned Z,C 2")
		     ("rjmp" "rjmp k; PC <- PC + k + 1; Relative Jump None 2")
		     ("ijmp" "ijmp; PC(15:0) <- Z, PC(21:16) <- 0; Indirect Jump to (Z) None 2")
		     ("eijmp" "eijmp; PC(15:0) <- Z, PC(21:16) <- EIND; Extended Indirect Jump to (Z) None 2")
		     ("jmp" "jmp k; PC <- k; Jump None 3")
		     ("rcall" "rcall k; PC <- PC + k + 1; Relative Call Subroutine None 3/4")
		     ("icall" "icall; PC(15:0) <- Z, PC(21:16) <- 0; Indirect Call to (Z) None 3/4")
		     ("eicall" "eicall; PC(15:0) <- Z, PC(21:16) <- EIND; Extended Indirect Call to (Z) None 4")
		     ("call" "call k; PC <- k; Call Subroutine None 4/5")
		     ("ret" "ret; PC <- STACK; Subroutine Return None 4/5")
		     ("reti" "reti; PC <- STACK; Interrupt Return I 4/5")))

(defun avr-asm-autodoc-mode (&optional arg)
  "Enable `avr-asm-autodoc'."
  (interactive "P")
  (cond ((< (prefix-numeric-value arg) 0) (setq avr-asm-autodoc-mode nil))
        (arg (setq avr-asm-autodoc-mode t))
        (t (setq avr-asm-autodoc-mode (not avr-asm-autodoc-mode))))
  (if avr-asm-autodoc-mode
      (progn 
        (avr-asm-autodoc-start-timer)
        (add-hook 'pre-command-hook 
                  'avr-asm-autodoc-pre-command-refresh-echo-area t))
    (avr-asm-autodoc-stop-timer)))

(defvar avr-asm-autodoc-last-message "")

(defun avr-asm-autodoc ()
  "Print some apropos information about the code at point, if applicable."
  (let ((current-command (avr-current-command)))
    (avr-asm-autodoc-message (concat current-command " not in database"))
    (let ((found (assoc-default current-command avr-asm-info 'string=)))
      (if found
	  (if (cdr found)
	      (avr-asm-autodoc-message (cadr found) (car found))
	      (avr-asm-autodoc-message (car found)))))))

(defun avr-current-command ()
  "Returns the string representation of the command on the current line"
  (let ((str (thing-at-point 'line)))
    (if (string-match "[\t ]*\\([a-z]+\\)" str)
	(match-string 1 str) "")))

(defcustom avr-asm-autodoc-use-multiline-p nil
  "If non-nil, allow long autodoc messages to resize echo area display."
  :type 'boolean
  :group 'avr-asm-ui)

(defun avr-asm-autodoc-message (doc-long &optional doc-short)
  "Display the autodoc documentation string DOC."
  (cond
   ((avr-asm-typeout-active-p)
    (setq avr-asm-autodoc-last-message "") ; no need for refreshing
    (avr-asm-typeout-message doc-long))
   (t 
    (unless avr-asm-autodoc-use-multiline-p
      (setq doc-long (avr-asm-oneliner (if doc-short doc-short doc-long))))
    (setq avr-asm-autodoc-last-message doc-long)
    (message "%s" doc-long))))

(defun avr-asm-autodoc-message-dimensions ()
  "Return the available width and height for pretty printing autodoc
messages."
  (cond
   ((avr-asm-typeout-active-p)
    ;; Use the full width of the typeout window;
    ;; we don't care about the height, as typeout window can be scrolled
    (values (window-width avr-asm-typeout-window)
            nil))
   (avr-asm-autodoc-use-multiline-p 
    ;; Use the full width of the minibuffer;
    ;; minibuffer will grow vertically if necessary
    (values (window-width (minibuffer-window))
            nil))
   (t
    ;; Try to fit everything in one line; we cut off when displaying
    (values 1000 1))))

(defun avr-asm-autodoc-pre-command-refresh-echo-area ()
  (unless (string= avr-asm-autodoc-last-message "")
    (if (avr-asm-autodoc-message-ok-p)
        (message "%s" avr-asm-autodoc-last-message)
      (setq avr-asm-autodoc-last-message ""))))

;;;;; Asynchronous message idle timer

(defvar avr-asm-autodoc-idle-timer nil
  "Idle timer for the next autodoc message.")

(defvar avr-asm-autodoc-delay 0.2
  "*Delay before autodoc messages are fetched and displayed, in seconds.")

(defun avr-asm-autodoc-start-timer ()
  "(Re)start the timer that prints autodocs every `avr-asm-autodoc-delay' seconds."
  (interactive)
  (when avr-asm-autodoc-idle-timer
    (cancel-timer avr-asm-autodoc-idle-timer))
  (setq avr-asm-autodoc-idle-timer
        (run-with-idle-timer avr-asm-autodoc-delay avr-asm-autodoc-delay
                             'avr-asm-autodoc-timer-hook)))

(defun avr-asm-autodoc-stop-timer ()
  "Stop the timer that prints autodocs.
See also `avr-asm-autodoc-start-timer'."
  (when avr-asm-autodoc-idle-timer
    (cancel-timer avr-asm-autodoc-idle-timer)
    (setq avr-asm-autodoc-idle-timer nil)))

(defun avr-asm-autodoc-timer-hook ()
  "Function to be called after each Emacs becomes idle.
When `avr-asm-autodoc-mode' is non-nil, print apropos information about
the symbol at point if applicable."
  (when (avr-asm-autodoc-message-ok-p)
    (condition-case err
        (avr-asm-autodoc)
      (error
       (setq avr-asm-autodoc-mode nil)
       (message "Error: %S; avr-asm-autodoc-mode now disabled." err)))))

(defun avr-asm-autodoc-message-ok-p ()
  "Return true if printing a message is currently okay (shouldn't
annoy the user)."
  (and (or (eq major-mode 'asm-mode)
	   (eq major-mode 'c-mode))
       avr-asm-autodoc-mode
       (or (null (current-message)) 
           (string= (current-message) avr-asm-autodoc-last-message))
       (not executing-kbd-macro)
       (not (and (boundp 'edebug-active) (symbol-value 'edebug-active)))
       (not cursor-in-echo-area)
       (not (eq (selected-window) (minibuffer-window)))))


;;;; Typeout frame

;; When a "typeout frame" exists it is used to display certain
;; messages instead of the echo area or pop-up windows.

(defvar avr-asm-typeout-window nil
  "The current typeout window.")

(defvar avr-asm-typeout-frame-properties
  '((height . 10) (minibuffer . nil))
  "The typeout frame properties (passed to `make-frame').")

(defun avr-asm-typeout-active-p ()
  (and avr-asm-typeout-window
       (window-live-p avr-asm-typeout-window)))

(defun avr-asm-typeout-message (format-string &rest format-args)
  (assert (avr-asm-typeout-active-p))
  (with-current-buffer (window-buffer avr-asm-typeout-window)
    (erase-buffer)
    (insert (apply #'format format-string format-args))))

(defun avr-asm-make-typeout-frame ()
  "Create a frame for displaying messages (e.g. arglists)."
  (interactive)
  (let ((frame (make-frame avr-asm-typeout-frame-properties)))
    (save-selected-window
      (select-window (frame-selected-window frame))
      (switch-to-buffer "*AVR-ASM-Typeout*")
      (setq avr-asm-typeout-window (selected-window)))))

(defun avr-asm-ensure-typeout-frame ()
  "Create the typeout frame unless it already exists."
  (interactive)
  (unless (avr-asm-typeout-active-p)
    (avr-asm-make-typeout-frame)))

;;;;From slime.el Version: 2.30 <ef2af895a9e79306f0789e72b101aa39e960c900>
;;;;line 780
(defun avr-asm-oneliner (string)
  "Return STRING truncated to fit in a single echo-area line."
  (substring string 0 (min (length string)
                           (or (cl-position ?\n string) most-positive-fixnum)
                           (1- (window-width (minibuffer-window))))))
