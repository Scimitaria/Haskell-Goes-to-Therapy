(REQUIRE :asdf)

; Pattern matching
(DEFUN 1st-pattern-op  (p) (CAAR p))  ; Returns *,?, or predicate from first pattern construct of p
(DEFUN 1st-pattern-var (p) (CADAR p)) ; Returns var predicate from first pattern construct of p
(DEFUN val (var alist) (REST (ASSOC var alist))) ; given v, returns k
(DEFUN pattern-list-p (p) (AND (CONSP p) (CONSP (FIRST p)))) ; consp checks if pair
(DEFUN handle-both-null (p s)
    "P and S both null"
    (IF (AND (NULL p) (NULL s)) '((:yes . :yes)))
)
(DEFUN handle-normal-recursion (p s)
    "first of P and S are EQL"
    (IF (ATOM (FIRST p)) (IF (EQL (FIRST p) (FIRST s)) (match6 (REST p) (REST s))))
)
(DEFUN handle-? (p s)
    "First p is of form (? X)"
    (IF (AND s (pattern-list-p p)) 
        (IF (EQL (1st-pattern-op p) '?)
            (LET ((rest-match (match6 (REST p) (REST s))))
                (IF rest-match (ACONS (1st-pattern-var p) (FIRST s) rest-match))
            )
        )
    )
)
(DEFUN handle-* (p s)
    "First p is of form (* X)"
    (IF (AND (pattern-list-p p) (EQL (1st-pattern-op p) '*))
        (LET ((pattern-var (1st-pattern-var p)) (rest-match NIL))
            (COND
                ; match 1 element of s
                ((AND s (SETF rest-match (match6 (REST p) (REST s)))) (ACONS pattern-var (LIST (FIRST s)) rest-match))
                ; match no elements of s
                ((SETF rest-match (match6 (REST p) s)) (ACONS pattern-var NIL rest-match))
                ; match more than 1 elements of s
                ((AND s (SETF rest-match (match6 p (REST s)))) (ACONS pattern-var (CONS (FIRST s) (val pattern-var rest-match)) (REST rest-match)))
                (T NIL)
            )
        )
    )
)
(DEFUN handle-restric-pred (p s)
    "First p is of form (PREDICATE X)"
    (IF (AND s (pattern-list-p p))
        (IF (MEMBER (1st-pattern-op p) '(? *))
            NIL
           (IF (APPLY (1st-pattern-op p) (LIST (FIRST s)))
               (LET ((rest-match (match6 (REST p) (REST s))) (pattern-variable (1st-pattern-var p)))
                    (IF rest-match 
                        (ACONS pattern-variable (FIRST s) rest-match)
                    )
               )
           )
        )
    )
)
(DEFUN match6 (p s)
    "finds correspondence between P and S"
    (COND
        ((handle-both-null p s))
        ((handle-normal-recursion p s))
        ((handle-? p s))
        ((handle-* p s))
        ((handle-restric-pred p s))
        (T NIL)
    )
)

; Print formatting
(DEFUN printl (message)
    "prints list without parens"
    ; print each element followed by space
    (MAPCAR #'(LAMBDA (txt) (FORMAT T "~a " txt)) message)
)
(DEFUN print-s (message)
    "Prints message as sentence"
    (printl (BUTLAST message))
    ; print last elem followed by period
    (FORMAT T "~a." (FIRST (LAST message)))
    (TERPRI)
)
(DEFUN print-q (message)
    "Prints message as question"
    (printl (BUTLAST message))
    ; print last elem followed by period
    (FORMAT T "~a?" (FIRST (LAST message)))
    (TERPRI)
)

; Word types
(DEFUN wword (word-count)
    "returns random question word"
    (NTH (MOD word-count 4) '(when why where how))
)
(DEFUN wpred (w)
    "Checks if question word"
    (MEMBER w '(why where when what which how))
)
(DEFUN dpred (w)
    "Checks if aux verb"
    (MEMBER w '(do can should would))
)
(DEFUN verbp (w)
    "Checks if known verb"
    (MEMBER w '(go have be try eat take help make get jump write type fill put turn compute think drink blink crash crunch add run walk swim fly))
)

(DEFUN punt (punt-count)
    "Postmodernist mode: ACTIVATE"
    (LET ((
            punts '(
                (please go on)
                (tell me more)
                (i see)
                (what does that indicate)
                (but why be concerned about)
                (just tell me how you feel)
                (very interesting)
                (we must see this in the proper context)
            )
        ))
        (NTH (MOD punt-count (LENGTH punts)) punts)
    )
)

(DEFUN you-me (w)
    "Changes word from 1st to 2nd person or vice versa"
    (COND
        ((EQL w     'i)   'you)
        ((EQL w    'me)   'you)
        ((EQL w   'you)     'i)
        ((EQL w    'my)  'your)
        ((EQL w  'your)    'my)
        ((EQL w 'yours)  'mine)
        ((EQL w  'mine) 'yours)
        ((EQL w    'am)   'are)
        (T w)
    )
)
(DEFUN you-me-map (lst)
    "applies you-me to a list"
    (MAPCAR (FUNCTION you-me) lst)
)
; Shrink
(DEFPARAMETER punt-count 0)
(DEFUN shrink (chat-output)
    "Simulation of a Rogerian psychiatrist"
    (WITH-OUTPUT-TO-STRING (*STANDARD-OUTPUT*) ; Capture output
    (LET ((word-count 0) b #| bindings after mapping |# s #| mapped input sentence |#)
        (SETF s (you-me-map chat-output))
        (COND
            ((NULL s)
                (WRITE-LINE "WELCOME TO MY SOFA!")
                (WRITE-LINE "PLEASE ENCLOSE YOUR INPUT IN PARENTHESES.")
            )
            ((OR (match6 '(bye) s) (match6 '(goodbye) s) (match6 '(farewell) s)) (WRITE-LINE "GOODBYE.") (UIOP:quit))
            ((SETF b (match6 '(you are (* x)) s))
             (INCF word-count)
             (print-s (APPEND '(please tell me) (LIST (wword word-count)) (val 'x b))) ; that last extracts *
            )
            ((SETF b (match6 '(you have (* x)) s)) (print-q (APPEND '(how long have you had) (val 'x b))))
            ((match6 '(you feel (* x)) s) (WRITE-LINE "I SOMETIMES FEEL THE SAME WAY."))
            ((match6 '(because  (* x)) s) (WRITE-LINE "IS THAT REALLY THE REASON?"))
            ((match6 NIL s) (WRITE-LINE "PLEASE SAY SOMETHING!"))
            ((SETF b (match6 '(yes          (* x)) s)) (print-q (APPEND '(how can you be so sure) (val 'x b))))
            ((SETF b (match6 '(me are       (* x)) s)) (print-s '(oh yeah i am) (val 'x b)))
            ((SETF b (match6 '((verbp v)    (* x)) s)) (print-q (APPEND '(why do you want me to) (LIST (val 'v b) (val 'x b)))))
            ((SETF b (match6 '((wpred w)    (* x)) s)) (print-s (APPEND '(you tell me) (LIST (val 'w b) (val 'x b)))))
            ((match6 '(do me think          (* x)) s)  (WRITE-LINE "I THINK YOU SHOULD ANSWER THAT YOURSELF."))
            ((SETF b (match6 '((dpred w) me (* x)) s)) (print-s (APPEND '(perhaps i) (LIST (val 'w b) (val 'x b)))))
            ((MEMBER 'dream s) (WRITE-LINE "FOR DREAM ANALYSIS SEE FREUD."))
            ((MEMBER 'love  s) (WRITE-LINE "ALL IS FAIR IN LOVE AND WAR."))
            ((MEMBER 'no    s) (WRITE-LINE "DON'T BE SO NEGATIVE."))
            ((MEMBER 'maybe s) (WRITE-LINE "BE MORE DECISIVE!"))
            ((MEMBER 'you   s) (print-s s))
            (T (INCF punt-count) (print-s (punt punt-count)))
        )
    ))
)

(DEFUN extract-tokens (output)
    "Returns the parenthesized word list in OUTPUT as a list of symbols"
    (LET ((start (POSITION (CHARACTER "(") output)) (*READ-EVAL* NIL))
        (IF start (VALUES (READ-FROM-STRING output T NIL :START start)))
    )
)
(DEFPARAMETER *markov-output* '())
(DEFPARAMETER *shrink-output* '())
(DOTIMES (_ 10)
    (SETF *shrink-output* (shrink *markov-output*))
    (FORMAT T "~v@A~%~v@A" 50 "SHRINK:" 50 *shrink-output*)
    (SLEEP 0.5)
    (SETF *markov-output* (UIOP:run-program `("./MarkovLN" ,*shrink-output*) :output :string))
    (WRITE-STRING *markov-output*)
    (SETF *markov-output* (extract-tokens *markov-output*))
    (SLEEP 0.5)
)
