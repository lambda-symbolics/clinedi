;;;; -- Input-decoder tests --

(in-package #:clinedi/tests)

(defun input-test--event (text)
  "Decode one event from TEXT."
  (with-input-from-string (stream text)
    (read-event :stream stream :escape-delay 0)))

(defun input-test--escape-sequence (body)
  "Return an escape-prefixed terminal sequence containing BODY."
  (concatenate 'string (string (code-char 27)) body))

(defun input-test--control-output (function)
  "Return the terminal control written by FUNCTION."
  (let ((stream (make-string-output-stream)))
    (funcall function :stream stream)
    (get-output-stream-string stream)))

(defun run-input-tests ()
  "Run semantic input-decoder regression tests."
  (check-equal "the NUL byte of Ctrl-Space" :focus-next
               (input-test--event (string (code-char 0))))
  (dolist (case '(("[1;1D" :left)
                  ("[1;1C" :right)
                  ("[1;1H" :home)
                  ("[1;1F" :end)
                  ("[1;1A" :up)
                  ("[1;1B" :down)
                  ("[1;69D" :word-left)
                  ("[1;69H" :scroll-top)
                  ("[3;1~" :delete)
                  ("[5;69~" :previous-section)
                  ("[27;5;97~" :home)
                  ("[27;5;101~" :end)
                  ("[27;2;65~" (:insert "A"))
                  ("[27;2;33~" (:insert "!"))
                  ("[65;2u" (:insert "A"))
                  ("[97:65;2u" (:insert "A"))
                  ("[49:33;2u" (:insert "!"))
                  ("[97::57344;5u" :home)
                  ("[101::57;5u" :end)
                  ("[97:65:97;6u" :home)
                  ("[97;69u" :home)
                  ("[9;65u" :complete)
                  ("[32;2u" (:insert " "))
                  ("[29483u" (:insert "猫"))
                  ("[128512u" (:insert "😀"))
                  ("OA" :up) ("OB" :down) ("OC" :right) ("OD" :left)
                  ("[116;5u" (:control #\t))
                  ("[84;5u" (:control #\t))
                  ("[116;6u" (:control #\t))
                  ("[49;5u" :ignore)
                  ("[-1u" :ignore)
                  ("[1114112u" :ignore)
                  ("[55296u" :ignore)
                  ("[57344u" :ignore)
                  ("[0u" :ignore)
                  ("[128u" :ignore)
                  ("[1;0D" :ignore)
                  ("[1;257D" :ignore)
                  ("[97;2;65u" :ignore)
                  ("[97:65:98:99;2u" :ignore)
                  ("[97::;5u" :ignore)
                  ("[97:65;2;1u" :ignore)
                  ("[27;2;65;66~" :ignore)
                  ("[97:0;2u" :ignore)
                  ("[97:55296;2u" :ignore)))
    (check-equal (format nil "numeric keyboard report ~A" (first case))
                 (second case)
                 (input-test--event (input-test--escape-sequence (first case)))))
  (dolist (case '(("[5~" :page-up)
                  ("[6~" :page-down)
                  ("[5;5~" :previous-section)
                  ("[6;5~" :next-section)
                  ("[1;5H" :scroll-top)
                  ("[7;5~" :scroll-top)
                  ("[1;5F" :scroll-bottom)
                  ("[8;5~" :scroll-bottom)
                  ("[<64;10;20M" (:scroll -1))
                  ("[<65;10;20M" (:scroll 1))
                  ("[<80;10;20M" (:scroll -1))
                  ("[<0;10;20M" (:click 10 20))
                  ("[<4;3;7M" (:click 3 7))
                  ("[<0;10;20m" (:release 10 20))
                  ("[<32;10;20M" (:drag 10 20))
                  ("[<36;5;6M" (:drag 5 6))
                  ("[<2;10;20m" :ignore)
                  ("[<35;10;20M" :ignore)
                  ("[<2;10;20M" :ignore)
                  ("[<0;0;20M" :ignore)
                  ("[<64;10;20m" :ignore)
                  ("[<96;10;20M" :ignore)
                  ("[<-64;10;20M" :ignore)
                  ("[<64;0;20M" :ignore)
                  ("[<64;10;20;1M" :ignore)
                  ("[<64;;20M" :ignore)))
    (check-equal (format nil "viewport input ~A" (first case))
                 (second case)
                 (input-test--event (input-test--escape-sequence (first case)))))
  (check-equal "bracketed paste enable control"
               (input-test--escape-sequence "[?2004h")
               (input-test--control-output #'enable-bracketed-paste))
  (check-equal "bracketed paste disable control"
               (input-test--escape-sequence "[?2004l")
               (input-test--control-output #'disable-bracketed-paste))
  (check-equal "printable input event"
               '(:insert "猫")
               (input-test--event "猫"))
  (check-equal "physical stream end is distinct from control-D"
               :stream-end
               (input-test--event ""))
  (check-equal "control-D editing event"
               :end-of-input
               (input-test--event (string (code-char 4))))
  (check-equal "control-B event"
               :left
               (input-test--event (string (code-char 2))))
  (check-equal "raw control-backspace event"
               :kill-word
               (input-test--event (string (code-char 8))))
  (check-equal "arrow-up event"
               :up
               (input-test--event (input-test--escape-sequence "[A")))
  (check-equal "arrow-down event"
               :down
               (input-test--event (input-test--escape-sequence "[B")))
  (check-equal "control-P history event"
               :history-previous
               (input-test--event (string (code-char 16))))
  (check-equal "control-N history event"
               :history-next
               (input-test--event (string (code-char 14))))
  (check-equal "unbound control-T event names its letter"
               '(:control #\t)
               (input-test--event (string (code-char 20))))
  (check-equal "unbound control-G event names its letter"
               '(:control #\g)
               (input-test--event (string (code-char 7))))
  (check-equal "shift-tab event"
               :complete-previous
               (input-test--event (input-test--escape-sequence "[Z")))
  (check-equal "delete event"
               :delete
               (input-test--event (input-test--escape-sequence "[3~")))
  (dolist (case '(("xterm control-left event" "[1;5D" :word-left)
                  ("short control-left event" "[5D" :word-left)
                  ("xterm control-right event" "[1;5C" :word-right)
                  ("short control-right event" "[5C" :word-right)
                  ("xterm alt-left event" "[1;3D" :word-left)
                  ("short alt-left event" "[3D" :word-left)
                  ("xterm alt-right event" "[1;3C" :word-right)
                  ("short alt-right event" "[3C" :word-right)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (case '(("meta-b event" "b" :word-left)
                  ("meta-f event" "f" :word-right)
                  ("meta-d event" "d" :kill-word-right)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (check-equal "meta-backspace event"
               :kill-word
               (input-test--event
                (input-test--escape-sequence (string (code-char 8)))))
  (check-equal "meta-delete event"
               :kill-word
               (input-test--event
                (input-test--escape-sequence (string (code-char 127)))))
  (check-equal "unknown meta-letter event"
               :escape
               (input-test--event
                (input-test--escape-sequence "x")))
  (check-equal "legacy alt-enter event"
               :insert-newline
               (input-test--event
                (concatenate 'string
                             (string (code-char 27))
                             (string #\return))))
  (dolist (case '(("CSI-u line-feed event" "[10u" :submit)
                  ("CSI-u carriage-return event" "[13u" :submit)
                  ("Kitty keypad Enter event" "[57414u" :submit)
                  ("Kitty keypad Enter with Num Lock" "[57414;129u" :submit)
                  ("Kitty modified keypad Enter with Num Lock" "[57414;130u" :insert-newline)
                  ("CSI-u tab event" "[9u" :complete)
                  ("CSI-u shift-tab event" "[9;2u" :complete-previous)
                  ("CSI-u control-tab event" "[9;5u" :focus-next)
                  ("CSI-u control-space event" "[32;5u" :focus-next)
                  ("modifyOtherKeys control-tab event" "[27;5;9~" :focus-next)
                  ("CSI-u escape event" "[27u" :escape)
                  ("CSI-u backspace event" "[127u" :backspace)
                  ("CSI-u control-D event" "[100;5u" :end-of-input)
                  ("modify-other-keys control-D event"
                   "[27;5;100~" :end-of-input)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (case '(("CSI-u control-A event" "[97;5u" :home)
                  ("CSI-u control-B event" "[98;5u" :left)
                  ("CSI-u control-E event" "[101;5u" :end)
                  ("CSI-u control-F event" "[102;5u" :right)
                  ("CSI-u control-H event" "[104;5u" :backspace)
                  ("CSI-u control-I event" "[105;5u" :complete)
                  ("CSI-u control-J event" "[106;5u" :submit)
                  ("CSI-u control-K event" "[107;5u" :kill-to-end)
                  ("CSI-u control-L event" "[108;5u" :clear-screen)
                  ("CSI-u control-M event" "[109;5u" :submit)
                  ("CSI-u control-N event" "[110;5u" :history-next)
                  ("CSI-u control-P event" "[112;5u" :history-previous)
                  ("CSI-u control-U event" "[117;5u" :kill-line)
                  ("CSI-u control-W event" "[119;5u" :kill-word)
                  ("modify-other-keys control-W event" "[27;5;119~" :kill-word)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (case '(("CSI-u alt-B event" "[98;3u" :word-left)
                  ("CSI-u alt-D event" "[100;3u" :kill-word-right)
                  ("CSI-u alt-F event" "[102;3u" :word-right)
                  ("CSI-u alt-backspace event" "[127;3u" :kill-word)
                  ("modify-other-keys alt-B event" "[27;3;98~" :word-left)
                  ("modify-other-keys alt-D event" "[27;3;100~" :kill-word-right)
                  ("modify-other-keys alt-F event" "[27;3;102~" :word-right)
                  ("modify-other-keys alt-backspace event"
                   "[27;3;127~" :kill-word)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (case `(("legacy alt-B event" "b" :word-left)
                  ("legacy alt-D event" "d" :kill-word-right)
                  ("legacy alt-F event" "f" :word-right)
                  ("legacy alt-backspace event"
                   ,(string (code-char 127))
                   :kill-word)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (code '(10 13 57414))
    (loop for modifier from 2 to 8
          do (check-equal
              (format nil "CSI-u modified Enter code ~D modifier ~D"
                      code modifier)
              :insert-newline
              (input-test--event
               (input-test--escape-sequence
                (format nil "[~D;~Du" code modifier))))))
  (loop for modifier from 2 to 8
        do (check-equal
            (format nil "modify-other-keys Enter modifier ~D" modifier)
            :insert-newline
            (input-test--event
             (input-test--escape-sequence
              (format nil "[27;~D;13~C" modifier #\~)))))
  (loop for code in '(10 13)
        do (loop for modifier from 2 to 8
                 do (check-equal
                     (format nil "xterm modified Enter code ~D modifier ~D"
                             code modifier)
                     :insert-newline
                     (input-test--event
                      (input-test--escape-sequence
                       (format nil "[~D;~D~C" code modifier #\~))))))
  (dolist (case '(("CSI-u control-backspace with BS" "[8;5u")
                  ("CSI-u control-backspace with DEL" "[127;5u")
                  ("modify-other-keys control-backspace with BS" "[27;5;8~")
                  ("modify-other-keys control-backspace with DEL" "[27;5;127~")
                  ("CSI-u alt-backspace with BS" "[8;3u")
                  ("CSI-u alt-backspace with DEL" "[127;3u")
                  ("modify-other-keys alt-backspace with BS" "[27;3;8~")
                  ("modify-other-keys alt-backspace with DEL" "[27;3;127~")))
    (check-equal (first case)
                 :kill-word
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (case '(("CSI-u alt-b event" "[98;3u" :word-left)
                  ("modify-other-keys alt-b event" "[27;3;98~" :word-left)
                  ("CSI-u alt-f event" "[102;3u" :word-right)
                  ("modify-other-keys alt-f event" "[27;3;102~" :word-right)
                  ("CSI-u alt-d event" "[100;3u" :kill-word-right)
                  ("modify-other-keys alt-d event" "[27;3;100~" :kill-word-right)))
    (check-equal (first case)
                 (third case)
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (dolist (case '(("CSI-u control-C event" "[99;5u")
                  ("modify-other-keys control-C event" "[27;5;99~")))
    (check-equal (first case)
                 :interrupt
                 (input-test--event
                  (input-test--escape-sequence (second case)))))
  (check-equal "lone escape event"
               :escape
               (input-test--event (string (code-char 27))))
  (check-equal "unknown CSI event"
               :ignore
               (input-test--event (input-test--escape-sequence "[9~")))
  (check-equal "bracketed paste is one event"
               (list :paste (format nil "one~%猫"))
               (input-test--event
                (concatenate 'string
                             (input-test--escape-sequence "[200~")
                             (format nil "one~%猫")
                             (input-test--escape-sequence "[201~"))))
  (values))
