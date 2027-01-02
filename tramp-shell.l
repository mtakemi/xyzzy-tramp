;;; -*- Mode: Lisp; Package: EDITOR; Encoding: utf-8 -*-
;;;
;;; Copyright (C) 2026 m.takemi
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; tramp-shell.l --- リモートのホストでシェルを動かす (Emacs の M-x shell 風)
;;;
;;; リモートのファイルのバッファで M-x shell を実行すると、そのファイルの
;;; ディレクトリでリモートのログインシェルを起動する (lisp/shell.l の shell が
;;; tramp-shell を呼ぶ)。
;;;
;;; - ファイルの読み書きとは別に ssh / plink をもう 1 つ起動する。認証は
;;;   tramp.l と同じで、覚えているパスワードも使う。
;;; - C-c でコマンドを止めたり sudo を使ったりできるように、リモートに端末を
;;;   割り当てる。入力した行はバッファにあるので、端末のエコーは止める。
;;;   カーソルを動かす出力は扱えないので TERM=dumb にし、シェルの行編集を切る。
;;;   行編集を切れないシェル (fish など) では、代わりに sh を起動する。
;;; - TERM=dumb でも色を付けるもの (プロンプトの設定や ls --color=always など) のために、
;;;   色や太字の制御文字 (ESC [ ... m) は文字の属性にする。カーソルの移動やタイトルの
;;;   設定など、ほかのエスケープシーケンスは取り除く。
;;; - 端末の幅は、バッファを表示する幅に合わせる。*shell-mode-hook* で折り返しを
;;;   変えられるように、shell-mode のあとで送る。あとでウィンドウの大きさを変えても、
;;;   端末の幅は変わらない。
;;; - コンテナ (/docker:) では docker exec -it を使う。docker は標準入力が端末でないと
;;;   端末を割り当てないので、疑似コンソールを標準入力にして起動する (make-process の
;;;   :pseudo-console :input)。docker を終わらせてもコンテナの中のシェルは残るので、
;;;   バッファを削除したときや xyzzy を終了したときに、別の docker exec で止める。
;;; - WSL のファイル (//wsl.localhost/DISTRO/PATH など) のバッファでは、wsl.exe で同じ
;;;   ようにシェルを起動する。ファイルは Windows から直接読み書きするので、tramp.l の
;;;   ファイル用の接続は使わない。残ったシェルは WSL が止める。
;;; - パスワードを求めるプロンプトが出たら、ミニバッファで入力する。C-g で
;;;   やめたあと、プロンプトで RET を押すと、もう一度入力できる。リモートの
;;;   プログラムはどんな文面でも出せるので、覚えたパスワードは送らず、
;;;   入力したものも覚えない。

(provide "tramp-shell")

(in-package "editor")

(require "tramp")
(require "shell")

(export '(*tramp-shell-use-colors*))

(defvar *tramp-shell-use-colors* t
  "non-nil なら、リモートのシェルの出力の色や太字を表示する。nil なら、制御文字を
取り除くだけで、色などは付けない。")

(defvar *tramp-shell-password-prompt-regexp*
  "\\(password\\|passphrase\\|passcode\\|\\bPIN\\b\\|verification code\\|パスワード\\|パスフレーズ\\)[^\n]*[:：] *$"
  "リモートのシェルで、秘密の入力を求めるプロンプト (最後の行) の正規表現。
大文字と小文字は区別しない。")

(defvar *tramp-shell-watch-interval* 0.3
  "パスワードのプロンプトが出たかどうかを調べる間隔 (秒)。")

;; パスワードを入力しているところなら t
(defvar *tramp-shell-reading* nil)

(defun tramp-shell-buffer-name (vec)
  (format nil "*Shell: ~A*" (tramp-connection-id vec)))

;; コンテナのシェルの (プロセス ファイル名の要素 (プロセス番号 . 目印)) のリスト
(defvar *tramp-docker-shells* nil)

(defun tramp-shell-running-p (buffer)
  (and (not (deleted-buffer-p buffer))
       (let ((process (buffer-process buffer)))
	 (and process (eq (process-status process) :run)))))

(defun tramp-shell-columns ()
  "選んでいるバッファを表示する桁数を返す。決まった桁数で折り返すならその桁数、
そうでなければウィンドウの幅。"
  (let ((fold (buffer-fold-width)))
    (if (integerp fold)
	fold
      (window-columns))))

(defun tramp-shell-send-columns (buffer)
  "*tramp-shell-script* が待っている端末の幅を送る。送るまでシェルは始まらない。"
  (when (tramp-shell-running-p buffer)
    (process-send-string (buffer-process buffer)
			 (format nil "~D~%" (tramp-shell-columns)))))

;;; 出力の色

;; 出力を処理している途中の状態。PENDING は、途中で切れたエスケープシーケンス。
;; FOREGROUND と BACKGROUND は端末の色の番号 (0〜15) で、nil は普通の色
(defstruct tramp-shell-output
  (pending "")
  foreground background bold underline strike-out reverse)

;; これより長いエスケープシーケンスは、終わりを待たずに捨てる
(defconstant *tramp-shell-escape-limit* 4096)

(defun tramp-shell-escape-end (string start)
  "STRING の START にある ESC から始まるエスケープシーケンスの終わりの位置を返す。
途中で切れていれば nil。続きとして正しくない文字は、シーケンスに含めない。"
  (let* ((end (length string))
	 (pos (1+ start))
	 (kind (and (< pos end) (char string pos))))
    (cond ((null kind) nil)
	  ;; CSI (ESC [ ... 終端文字)
	  ((char= kind #\[)
	   (loop
	     (incf pos)
	     (when (>= pos end)
	       (return nil))
	     (let ((c (char string pos)))
	       (cond ((char<= #\@ c #\~) (return (1+ pos)))
		     ((not (char<= #\SPC c #\?)) (return pos))))))
	  ;; 文字列の付くもの (OSC など)。BEL か ESC \ で終わる。改行は含まれないので、
	  ;; 終わりのないものがあとの行まで消さないように、そこでやめる
	  ((find kind "]PX^_k")
	   (loop
	     (incf pos)
	     (when (>= pos end)
	       (return nil))
	     (let ((c (char string pos)))
	       (cond ((char= c #\C-g) (return (1+ pos)))
		     ((char= c #\LFD) (return pos))
		     ((char= c #\ESC)
		      (return (cond ((>= (1+ pos) end) nil)
				    ((char= (char string (1+ pos)) #\\) (+ pos 2))
				    (t pos))))))))
	  ;; 文字集合の切り替え (ESC ( B など) と、その他の ESC x
	  (t
	   (while (and (< pos end) (char<= #\SPC (char string pos) #\/))
	     (incf pos))
	   (cond ((>= pos end) nil)
		 ((char<= #\0 (char string pos) #\~) (1+ pos))
		 (t pos))))))

(defun tramp-shell-sgr-codes (params)
  "ESC [ PARAMS m の PARAMS を、番号のリストのリストにする。: でつながった番号は
1 つのリストになる。省いた番号は nil。数字と区切り以外があれば :invalid を返す。"
  (let ((codes nil) (group nil) (number nil))
    (dotimes (i (length params))
      (let* ((c (char params i))
	     (digit (digit-char-p c)))
	(cond (digit
	       (setq number (+ (* (or number 0) 10) digit)))
	      ((char= c #\:)
	       (push number group)
	       (setq number nil))
	      ((char= c #\;)
	       (push (nreverse (cons number group)) codes)
	       (setq group nil number nil))
	      (t
	       (return-from tramp-shell-sgr-codes :invalid)))))
    (nreverse (cons (nreverse (cons number group)) codes))))

(defun tramp-shell-rgb-color (r g b)
  "色の強さ (0〜255) に近い、端末の 16 色の番号を返す。"
  (let ((high (max r g b))
	(low (min r g b)))
    (if (<= (* (- high low) 4) high)
	;; 灰色
	(cond ((< high 64) 0)
	      ((< high 160) 8)
	      ((< high 224) 7)
	      (t 15))
      (let ((middle (/ (+ high low) 2)))
	(+ (if (> r middle) 1 0)
	   (if (> g middle) 2 0)
	   (if (> b middle) 4 0)
	   (if (>= high 224) 8 0))))))

(defun tramp-shell-extended-color (args)
  "38 と 48 に続く番号 ARGS (5 N か 2 R G B) の色の番号を返す。正しくなければ nil。"
  (let ((mode (car args))
	(numbers (last args (if (eql (car args) 2) 3 1))))
    (when (and (>= (length args) (if (eql mode 2) 4 2))
	       (every #'(lambda (n) (and n (<= n 255))) numbers))
      (case mode
	(2 (apply #'tramp-shell-rgb-color numbers))
	(5 (let ((n (car numbers)))
	     (cond ((< n 16) n)
		   ((< n 232)
		    (flet ((level (x)
			     (if (zerop x) 0 (+ 55 (* x 40)))))
		      (decf n 16)
		      (tramp-shell-rgb-color (level (floor n 36))
					     (level (mod (floor n 6) 6))
					     (level (mod n 6)))))
		   (t
		    (let ((gray (+ 8 (* (- n 232) 10))))
		      (tramp-shell-rgb-color gray gray gray))))))))))

(defun tramp-shell-set-style (output params)
  "ESC [ PARAMS m に従って、OUTPUT の色や太字を変える。"
  (let ((codes (tramp-shell-sgr-codes params)))
    (unless (eq codes :invalid)
      (while codes
	(let* ((group (pop codes))
	       (code (or (car group) 0)))
	  (cond ((member code '(38 48 58))
		 (let ((args (cdr group)))
		   (unless args
		     ;; ; で区切ったものは、色の番号もあとに続いている
		     (let ((mode (car (pop codes))))
		       (push mode args)
		       (dotimes (i (case mode (2 3) (5 1) (t 0)))
			 (push (if codes (or (car (pop codes)) 0) nil) args))
		       (setq args (nreverse args))))
		   (let ((color (tramp-shell-extended-color args)))
		     (when color
		       (case code
			 (38 (setf (tramp-shell-output-foreground output) color))
			 (48 (setf (tramp-shell-output-background output) color)))))))
		((<= 30 code 37)
		 (setf (tramp-shell-output-foreground output) (- code 30)))
		((<= 90 code 97)
		 (setf (tramp-shell-output-foreground output) (- code 82)))
		((<= 40 code 47)
		 (setf (tramp-shell-output-background output) (- code 40)))
		((<= 100 code 107)
		 (setf (tramp-shell-output-background output) (- code 92)))
		(t
		 (case code
		   (0 (setf (tramp-shell-output-foreground output) nil
			    (tramp-shell-output-background output) nil
			    (tramp-shell-output-bold output) nil
			    (tramp-shell-output-underline output) nil
			    (tramp-shell-output-strike-out output) nil
			    (tramp-shell-output-reverse output) nil))
		   (1 (setf (tramp-shell-output-bold output) t))
		   ;; 4:0 は下線なし
		   (4 (setf (tramp-shell-output-underline output)
			    (not (eql (second group) 0))))
		   (7 (setf (tramp-shell-output-reverse output) t))
		   (9 (setf (tramp-shell-output-strike-out output) t))
		   (22 (setf (tramp-shell-output-bold output) nil))
		   (24 (setf (tramp-shell-output-underline output) nil))
		   (27 (setf (tramp-shell-output-reverse output) nil))
		   (29 (setf (tramp-shell-output-strike-out output) nil))
		   (39 (setf (tramp-shell-output-foreground output) nil))
		   (49 (setf (tramp-shell-output-background output) nil))))))))))

(defun tramp-shell-dark-p (buffer)
  "BUFFER の背景が暗い色なら t を返す。"
  (let ((color (svref (get-buffer-colors buffer) 1)))	; BGR
    (< (+ (* 299 (logand color 255))
	  (* 587 (logand (ash color -8) 255))
	  (* 114 (logand (ash color -16) 255)))
       128000)))

(defun tramp-shell-text-color (color dark)
  "端末の色の番号 COLOR (0〜15) を、set-text-attribute の色の番号にする。xyzzy の番号は
1〜7 が明るい色、8 が黒、9〜15 が暗い色。背景が暗い (DARK) ときは明るい色、明るいときは
暗い色を使って、どちらでも読めるようにする。"
  (case color
    (0 8)
    (7 (if dark 7 15))
    (8 15)
    (15 7)
    (t (+ (logand color 7) (if dark 0 8)))))

(defun tramp-shell-attributes (output dark)
  "OUTPUT の色や太字を、set-text-attribute のキーワード引数にする。何もなければ nil。"
  (let ((foreground (tramp-shell-output-foreground output))
	(background (tramp-shell-output-background output))
	(bold (tramp-shell-output-bold output))
	(underline (tramp-shell-output-underline output))
	(strike-out (tramp-shell-output-strike-out output)))
    (when (tramp-shell-output-reverse output)
      (psetq foreground (or background (if dark 0 15))
	     background (or foreground (if dark 15 0))))
    (when (or foreground background bold underline strike-out)
      (list :foreground (and foreground (tramp-shell-text-color foreground dark))
	    :background (and background (tramp-shell-text-color background dark))
	    :bold bold :underline underline :strike-out strike-out))))

(defun tramp-shell-insert-output (output string)
  "STRING をポイントに挿入する。色などの制御文字は属性にして、ほかのエスケープ
シーケンスは取り除く。"
  (let* ((text (concat (tramp-shell-output-pending output) string))
	 (end (length text))
	 (dark (tramp-shell-dark-p (selected-buffer)))
	 (pos 0))
    (setf (tramp-shell-output-pending output) "")
    (while (< pos end)
      ;; SO と SI (文字集合の切り替え) も取り除く
      (let ((next (or (string-match "[\033\016\017]" text pos) end)))
	(when (< pos next)
	  (let ((from (point))
		(attributes (and *tramp-shell-use-colors*
				 (tramp-shell-attributes output dark))))
	    (insert (substring text pos next))
	    (when attributes
	      (apply #'set-text-attribute from (point) 'tramp-shell attributes))))
	(setq pos next)
	(when (< pos end)
	  (if (char/= (char text pos) #\ESC)
	      (incf pos)
	    (let ((escape-end (tramp-shell-escape-end text pos)))
	      (cond (escape-end
		     (when (and (> (- escape-end pos) 2)
				(char= (char text (1+ pos)) #\[)
				(char= (char text (1- escape-end)) #\m))
		       (tramp-shell-set-style
			output (substring text (+ pos 2) (1- escape-end))))
		     (setq pos escape-end))
		    (t
		     (when (<= (- end pos) *tramp-shell-escape-limit*)
		       (setf (tramp-shell-output-pending output) (substring text pos)))
		     (setq pos end))))))))))

(defun tramp-shell-filter (buffer marker output string)
  "シェルの出力 STRING を BUFFER の MARKER の位置に入れる。入力中の文字は、出力のあとに
残る。"
  (unless (deleted-buffer-p buffer)
    (let ((follow (and (eq (selected-buffer) buffer)
		       (eql (point) (marker-point marker)))))
      (save-excursion
	(set-buffer buffer)
	(save-restriction
	  (widen)
	  (goto-char (or (marker-point marker) (point-max)))
	  (tramp-shell-insert-output output string)
	  (set-marker marker)))
      (when follow
	(goto-char (marker-point marker)))
      (when (get-buffer-window buffer)
	;; 一度に多くの行が出ても、最後の行をウィンドウの下端に表示する
	(let ((*jump-scroll-threshold* 1000000))
	  (declare (special *jump-scroll-threshold*))
	  (refresh-screen))))))

(defun tramp-shell-set-filter (buffer)
  (let* ((process (buffer-process buffer))
	 (marker (process-marker process))
	 (output (make-tramp-shell-output)))
    (set-process-filter process
			#'(lambda (process string)
			    (tramp-shell-filter buffer marker output string)))))

(defun tramp-shell (vec)
  "VEC のホストのシェルのバッファを選ぶ。動いていなければ、VEC のディレクトリで
起動する。"
  (let* ((name (tramp-shell-buffer-name vec))
	 (old (find-buffer name)))
    (if (and old (tramp-shell-running-p old))
	(set-buffer old)
      (let* ((conn (tramp-open-connection vec t))
	     (buffer (tramp-connection-buffer conn)))
	(when (tramp-connection-docker-shell conn)
	  (push (list (tramp-connection-process conn) vec
		      (tramp-connection-docker-shell conn))
		*tramp-docker-shells*))
	(set-buffer buffer)
	;; 前に使ったバッファの内容を引き継ぐ
	(when old
	  (let* ((attributes nil)
		 (text (save-excursion
			 (set-buffer old)
			 (goto-char (point-max))
			 (unless (bolp)
			   (insert "\n"))
			 (setq attributes (list-text-attributes))
			 (buffer-substring (point-min) (point-max)))))
	    (goto-char (point-min))
	    (insert text)
	    (dolist (x attributes)
	      (apply #'set-text-attribute x))
	    ;; 先頭にあるマーカーは挿入しても動かないので、出力が前の内容の前に入る
	    (set-marker (process-marker (buffer-process buffer)) (point-max))
	    (set-buffer-modified-p nil old)
	    (delete-buffer old)))
	(rename-buffer name buffer)
	(setf (gethash buffer *tramp-shells*) vec)
	;; 作業用コピーのフォルダを引き継がない。WSL なら元のバッファのディレクトリの
	;; ままにする (確かめに行くと、権限がないときにパスワードを聞かれることがある)
	(unless (tramp-wsl-p vec)
	  (set-default-directory (user-homedir-pathname) buffer))
	(tramp-shell-set-filter buffer)
	(unwind-protect
	    (shell-mode)
	  (tramp-shell-send-columns buffer))
	(goto-char (point-max))
	(tramp-shell-start-watching)))
    t))

(defun tramp-shell-directory (dir)
  "リモートのディレクトリ DIR でシェルを開く。"
  (tramp-shell (tramp-dissect-file-name dir)))

(defun tramp-shell-wsl (dir)
  "WSL のディレクトリ DIR (//wsl.localhost/DISTRO/PATH など) でシェルを開く。"
  (tramp-shell (tramp-wsl-vec dir)))

;;; コンテナに残ったシェルの後始末

(defun tramp-docker-sweep-shells (&optional all)
  "docker が終了したシェルを、コンテナの中でも終わらせる (exit で終わっていれば何も
起きない)。ALL が non-nil なら、動いているものも終わらせる。"
  (dolist (x (copy-list *tramp-docker-shells*))
    (when (or all (not (eq (process-status (first x)) :run)))
      (setq *tramp-docker-shells* (delete x *tramp-docker-shells*))
      (tramp-docker-kill-shell (second x) (third x)))))

(defun tramp-docker-end-shells ()
  "xyzzy を終了するときに呼ばれる。"
  (tramp-docker-sweep-shells t))

(add-hook '*kill-xyzzy-hook* 'tramp-docker-end-shells)

;;; パスワードの入力

(defun tramp-shell-password-prompt (buffer)
  "BUFFER でパスワードのプロンプトが出ていて、まだ何も入力していなければ、
プロンプトの行を返す。"
  (when (tramp-shell-running-p buffer)
    (let ((marker (process-marker (buffer-process buffer))))
      (save-excursion
	(set-buffer buffer)
	(goto-char (point-max))
	(when (eql (marker-point marker) (point))
	  (let ((line (buffer-substring (progn (goto-bol) (point)) (point-max))))
	    (and (string-matchp *tramp-shell-password-prompt-regexp* line)
		 line)))))))

(defun tramp-shell-send-password (buffer prompt)
  "PROMPT を表示して、入力した文字を表示せずに読み、BUFFER のシェルに送る。"
  (let ((*tramp-shell-reading* t))
    (let ((password (tramp-read-password
		     (format nil "~A: ~A"
			     (tramp-connection-id (gethash buffer *tramp-shells*))
			     (string-trim " " prompt)))))
      (when (tramp-shell-running-p buffer)
	(process-send-string (buffer-process buffer) (concat password "\n"))))))

;; キーボードマクロからシェルに送った入力の (バッファ . 時刻)。プロンプトは、マクロの
;; 実行が終わってから出ることが多い
(defvar *tramp-shell-macro-input* nil)

(defun tramp-shell-note-input ()
  "シェルに 1 行送ったときに、lisp/shell.l から呼ばれる。"
  (setq *tramp-shell-macro-input*
	(and (si:kbd-macro-running-p)
	     (cons (selected-buffer) (get-internal-real-time)))))

(defun tramp-shell-macro-input-p (buffer)
  "BUFFER の、いま出ているプロンプトが、直前 (10 秒以内) のキーボードマクロの入力による
ものなら t を返す。1 回だけ使う (パスワードが間違っていて、もう一度聞かれたら nil)。"
  (let ((input *tramp-shell-macro-input*))
    (setq *tramp-shell-macro-input* nil)
    (and input
	 (eq (car input) buffer)
	 (< (- (get-internal-real-time) (cdr input))
	    (* 10 internal-time-units-per-second)))))

;; 入力を求めたプロンプトの (バッファ . 位置)。C-g でやめたあとに聞き直さない
(defvar *tramp-shell-asked* nil)

(defun tramp-shell-watch ()
  "選んでいるリモートのシェルにパスワードのプロンプトが出ていたら、入力させる。"
  (tramp-docker-sweep-shells)
  (let ((running nil))
    (maphash #'(lambda (buffer vec)
		 (declare (ignore vec))
		 (cond ((tramp-shell-running-p buffer)
			(setq running t))
		       ((deleted-buffer-p buffer)
			(remhash buffer *tramp-shells*))))
	     *tramp-shells*)
    (if running
	(let ((buffer (selected-buffer)))
	  (when (and (not *tramp-shell-reading*)
		     (gethash buffer *tramp-shells*)
		     (not (minibuffer-window-p (selected-window)))
		     (not (tramp-filer-open-p)))
	    (let ((prompt (tramp-shell-password-prompt buffer)))
	      (when prompt
		(let ((asked (cons buffer (marker-point
					   (process-marker (buffer-process buffer))))))
		  (unless (equal asked *tramp-shell-asked*)
		    (setq *tramp-shell-asked* asked)
		    (handler-case
			(let ((*tramp-macro-replay* (tramp-shell-macro-input-p buffer)))
			  (declare (special *tramp-macro-replay*))
			  (tramp-shell-send-password buffer prompt))
		      (quit (c)
			(si:*print-condition c)))))))))
      (stop-timer 'tramp-shell-watch))))

(defun tramp-shell-start-watching ()
  (stop-timer 'tramp-shell-watch)
  (start-timer *tramp-shell-watch-interval* 'tramp-shell-watch))

;;; lisp/shell.l から (tramp-init.l を通して) 呼ばれる

(defun tramp-shell-answer-prompt ()
  "パスワードのプロンプトが出ていたら、入力させて送り、t を返す。"
  (let* ((buffer (selected-buffer))
	 (prompt (tramp-shell-password-prompt buffer)))
    (when prompt
      (tramp-shell-send-password buffer prompt)
      t)))

(defun tramp-shell-send-interrupt ()
  "リモートで動いているコマンドを Ctrl+C で止める。"
  (let ((buffer (selected-buffer)))
    (unless (tramp-shell-running-p buffer)
      (error "サブプロセスはないで"))
    (process-send-string (buffer-process buffer) (string (code-char 3)))))
