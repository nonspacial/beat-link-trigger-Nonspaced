(show/require-version show "8.0.0")

;; Where TouchDesigner listens for OSC. If it runs on another machine, put
;; that machine's IP address here instead of "127.0.0.1". The port must
;; match the Network Port of the OSC In CHOP and OSC In DAT.
;; The last number is how many times a second changes are checked.
(td-start "127.0.0.1" 10000 30)
