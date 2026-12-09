
(in-package #:translator)

(defparameter *current-file* "NONE"
  "Name of current VM file being translated.")

(defparameter *function-call-stack* '("init")
  "Stack that keeps track of current function name.
Push new function name when we enter a new function, then
pop on a return.")

(defparameter +inc-stack+ '("@SP" "M=M+1")
  "Commands to increment stack pointer.")

(defparameter +dec-stack+ '("@SP" "M=M-1")
  "Commands to decrement stack pointer.")

(defparameter +sp-address+ '("@SP" "A=M")
  "Get the address of the top of the stack.")

(defun cmd-list (&rest cmds)
  "Create a list of commands. Values in CMDS can be a string or a
list of strings. Function will flatten sublists."
  (flet ((wrap (x)
           (if (listp x)
               x
               (list x))))
    (flet ((wrap-append (x1 x2)
             (append (wrap x1)
                     (wrap x2))))
      (reduce #'wrap-append cmds))))

(defun flatten (lists)
  "Flatten a list of lists."
  (reduce 'append lists))

(defparameter +pop-to-d+
  (cmd-list +dec-stack+ "A=M" "D=M")
  "Commands to pop from top of stack to D register.")

(defparameter +push-d+
  (cmd-list +sp-address+ "M=D" +inc-stack+)
  "Commands to push from register D to the stack.")

(defun binary-function (alu-cmd)
  "Generate ASM commands to perform the specified ALU command on
the top two stack values."
  (cmd-list +pop-to-d+ +dec-stack+ "A=M" alu-cmd +inc-stack+))

(defun unary-function (alu-cmd)
  "Generate ASM commands to perform the specified ALU command on
the top stack value."
  (cmd-list +dec-stack+ "A=M" alu-cmd +inc-stack+))

(defparameter +arithmetic-alist+
  `(("add" ,(binary-function "M=D+M"))
    ("sub" ,(binary-function "M=M-D"))
    ("neg" ,(unary-function "M=-M"))
    ("and" ,(binary-function "M=D&M"))
    ("or" ,(binary-function "M=D|M"))
    ("not" ,(unary-function "M=!M")))
  "Mappings between function keyword and ASM commands.
This is only for 'fixed' commands: for predicate commands, we'll need to
dynamically generate at runtime.")

(defparameter +predicate-alist+
  '(("eq" "JEQ")
    ("gt" "JGT")
    ("lt" "JLT"))
  "Mapping between VM predicate function and CPU jump instruction.")

(defparameter +segment-alist+
  '(("local" "LCL")
    ("argument" "ARG")
    ("this" "THIS")
    ("that" "THAT"))
  "Mapping between VM segment keyword and Hack ASM address keyword.")

(defparameter +label-number+ 0)
(defun numbered-label (base &key override)
  "Create a new label from the provide BASE string and the label
counter +label-number+. Use OVERRIDE to provide fixed label number."
  (let ((number (if override
                    override
                    (prog1
                        +label-number+
                      (setf +label-number+ (+ +label-number+ 1))))))
    (format nil "~A~A" base number)))

(defun function-label (label &key new
                               (function (first *function-call-stack*)))
  "Create a label using user-defined LABEL string plus FUNCTION. If no 
value is provided for FUNCTION, take the first element of the 
*function-call-stack* variable. Use NEW variable to indicate if it's a
new label: e.g. new = (thisLabel), not new = @thisLabel"
  ;; TODO: label character validation
  (let ((base-name (cc function "$" label)))
    (format-label base-name :new new)))

(defun format-label (label &key new)
  "Format the LABEL as either (label) or @label. Use the NEW boolean 
to indicate if label is new or not. New Label = (label)"
  (if new
      (cc "(" label ")")
      (cc "@" label)))

(defun cc (&rest sequence)
  "Just a shorter concatenate function."
  (apply #'concatenate 'string sequence))

(defun a-find (value alist)
  "Find a string VALUE in the ALIST."
  (assoc value alist :test #'equalp))

(defun generate-predicate (vm-cmd)
  (let* ((asm-cmd (second (a-find vm-cmd +predicate-alist+)))
         (jump-cmd (cc "D;" asm-cmd))
         (true-base (numbered-label (cc asm-cmd "_TRUE_")))
         (end-base (numbered-label (cc asm-cmd "_END_")))
         (at-true (format-label true-base))
         (at-end (format-label end-base))
         (true-label (format-label true-base :new t))
         (end-label (format-label end-base :new t)))
    (cmd-list +pop-to-d+ +dec-stack+ "A=M" "M=M-D" "D=M" at-true
              jump-cmd +sp-address+ "M=0" at-end "0;JMP" true-label
              +sp-address+ "M=-1" end-label +inc-stack+)))

(defun translate-arithmetic (command)
  (let* ((cmd (first command))
         (arithmetic-result (a-find cmd +arithmetic-alist+)))
    (cond (arithmetic-result (second arithmetic-result))
          ((a-find cmd +predicate-alist+) (generate-predicate cmd))
          (t (error "Unknown arithmetic command ~A" command)))))

(defun segment-address-plus (pointer i)
  "ASM instructions for the address at the POINTER
plus I."
  (segment-address pointer i "D+A"))

(defun segment-address-minus (pointer i)
  "ASM instructions for the address at the POINTER
minus I."
  (segment-address pointer i "A-D"))

(defun segment-address (pointer i operand)
  "Return ASM instructions to get the address at the POINTER
address plus or minus I.
POINTER can have @ char in front or not.
I can be a string or an integer."
  (let ((operation (cc "A=" operand))
        (at-pointer (if (eql #\@ (char pointer 0))
                        pointer
                        (format-label pointer)))
        (i-string (if (stringp i) i (write-to-string i))))
    (if (equalp i-string "0")
        (cmd-list at-pointer "A=M")
        (cmd-list (format-label i-string) "D=A" at-pointer "A=M" operation))))

(defun pointer-name (number)
  "Translate pointer number into either this or that."
  (cond ((equalp number "0") "@THIS")
        ((equalp number "1") "@THAT")
        (t (error "Cannot use invalid pointer number: ~A" number))))

(defun temp-address (number)
  "Return the address for temp + NUMBER."
  (format nil "@~A" (+ 5 (parse-integer number))))

(defun static-name (number &optional (filename *current-file*))
  "Return name for static variable."
  (format nil "@~A" (cc filename "." number)))

(defun translate-push (command)
  (let* ((a1 (arg1 command :C_PUSH))
         (a2 (arg2 command :C_PUSH))
         (segment (second (a-find a1 +segment-alist+))))
    (cond ((equalp a1 "constant")
           (cmd-list (format-label a2) "D=A" +push-d+))
          (segment
           (cmd-list (segment-address-plus segment a2) "D=M" +push-d+))
          ((equalp a1 "pointer")
           (cmd-list (pointer-name a2) "D=M" +push-d+))
          ((equalp a1 "temp")
           (cmd-list (temp-address a2) "D=M" +push-d+))
          ((equalp a1 "static")
           (cmd-list (static-name a2) "D=M" +push-d+))
          (t (error "Cannot push to unknown segment type ~A" a1)))))

(defun translate-pop (command)
  (let* ((a1 (arg1 command :C_PUSH))
         (a2 (arg2 command :C_PUSH))
         (segment (second (a-find a1 +segment-alist+))))
    (cond (segment
           (cmd-list (segment-address-plus segment a2) "D=A" "@R13" "M=D"
                     +pop-to-d+ "@R13" "A=M" "M=D"))
          ((equalp a1 "pointer")
           (cmd-list +pop-to-d+ (pointer-name a2) "M=D"))
          ((equalp a1 "temp")
           (cmd-list +pop-to-d+ (temp-address a2) "M=D"))
          ((equalp a1 "static")
           (cmd-list +pop-to-d+ (static-name a2) "M=D"))
          (t (error "Cannot pop to unknown segment type ~A" a1)))))

(defun translate-label (command)
  (let ((name (arg1 command :C_LABEL)))
    (list (function-label name :new t))))

(defun translate-goto (command)
  (let* ((name (arg1 command :C_GOTO))
         (label (function-label name)))
    (cmd-list label "0;JMP")))

(defun translate-if (command)
  (let* ((name (arg1 command :C_GOTO))
         (label (function-label name)))
    (cmd-list +pop-to-d+ label "D;JNE")))

(defun translate-function (command)
  (let* ((name (arg1 command :C_FUNCTION))
         (num-args (parse-integer (arg2 command :C_FUNCTION)))
         (push-zero (cmd-list "D=0" +push-d+))
         (zeros-cmds (loop repeat num-args
                           collect push-zero)))
    (prog1 
        (cmd-list (format-label name :new t)
                  (flatten zeros-cmds))
      (push name *function-call-stack*))))

(defun translate-return ()
  (let* ((frame "@R13")
         (ret "@R14")
         (frame-refers
           (loop for p in `("@THAT" "@THIS" "@ARG" "@LCL" ,ret)
                 for i from 1
                 collect (cmd-list (segment-address-minus frame i)
                                   "D=M" p "M=D"))))
    (prog1
        (cmd-list "@LCL" "D=M" frame "M=D"
                  (first (last frame-refers))
                  +pop-to-d+ "@ARG" "A=M" "M=D"
                  (segment-address-plus "ARG" 1) "D=A" "@SP" "M=D"
                  (reduce 'append (subseq frame-refers 0 4))
                  ret "A=M" "0;JMP")
      (pop *function-call-stack*))))

(defun push-value-at-address (address-name)
  "Push the value of the specified ADDRESS-NAME. No need to
add the @ prefix."
  (let ((address (format-label address-name)))
    (cmd-list address "D=M" +push-d+)))



(defun translate-call (command)
  (let* ((name (arg1 command :C_CALL))
         (func-address (format-label name))
         (num-args (parse-integer (arg2 command :C_CALL)))
         (arg-minus (format-label (write-to-string (+ num-args 5))))
         (return-address (numbered-label
                          (cc (first *function-call-stack*) "_return")))
         (push-return (cmd-list (format-label return-address) "D=A" +push-d+))
         (pushes (loop for l in `("LCL" "ARG" "THIS" "THAT")
                       collect (push-value-at-address l))))
    (cmd-list push-return
              (flatten pushes)
              arg-minus "D=A" "@SP" "D=M-D" "@ARG" "M=D"
              "@SP" "D=M" "@LCL" "M=D"
              func-address "0;JMP"
              (format-label return-address :new t))))

(defun translate-vm-command (line)
  "Translates the VM command into the equivalent assembly commands.
LINE is expected to be a single string. Returns a list of ASM string commands."
  (let ((command (process-and-split-line line)))
    (when command
      (let ((type (get-command-type command)))
        (case type
          (:C_ARITHMETIC (translate-arithmetic command))
          (:C_PUSH (translate-push command))
          (:C_POP (translate-pop command))
          (:C_LABEL (translate-label command))
          (:C_GOTO (translate-goto command))
          (:C_IF (translate-if command))
          (:C_FUNCTION (translate-function command))
          (:C_RETURN (translate-return))
          (:C_CALL (translate-call command))
          (t (error "Cannot translate unknown command type: ~A~%" line)))))))

(defun init-commands ()
  "Get a list of VM commands to initialise the VM program.
Sets Stack Pointer to 256, then calls Sys.init function."
  (cmd-list "@256" "D=A" "@SP" "M=D"
            (translate-vm-command "call Sys.init 0")))

(defun write-asm-file (input-files output)
  "Write the VM INPUT-FILES to the specified OUTPUT file."
  (with-open-file (f output :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
    (write-line "// initialisation" f)
    (dolist (asm-cmd (init-commands))
      (when asm-cmd
        (write-line asm-cmd f)))
    (dolist (vm-file input-files)
      (let ((contents (read-vm-file vm-file))
            (in-progress-file (pathname-name vm-file)))
        (setf *current-file* in-progress-file)
        (write-line (cc "// " in-progress-file) f)
        (dolist (line contents)
          (let ((cmds (translate-vm-command line)))
            (dolist (asm-cmd cmds)
              (when asm-cmd
                (write-line asm-cmd f)))))))))

;; testing functions
(defun print-cmd-list (l)
  (dolist (i l) (format t "~A~%" i)))

(defun translate-list (vm-cmd-list)
  (flatten (mapcar #'translate-vm-command vm-cmd-list)))

(defun translate-print (&rest vm-cmd-list)
  (print-cmd-list (translate-list vm-cmd-list)))
