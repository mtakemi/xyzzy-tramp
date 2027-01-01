; -*- Mode: Lisp; Encoding: utf-8 -*-
; NetInstaller (xyzzy 0.2.2.300 以降に同梱) 用のパッケージの一覧。UTF-8 で保存すること。
; 公開するときは、"version" と "time" (universal-time) を上げる。time が増えると更新と判定される。
; "file"、"src"、"sha256" は CI が加えるので、書かない。手順は DEVELOPMENT.md。
; ファイルを増やしたら "install-files" と、コンパイルするものは ni-install.l にも加える。
; "install-files" の tramp/ は zip の中のフォルダで、リポジトリでは直下のファイルを指す。
; インストール先の xyzzy-extensions は、前の版から更新できるように変えない。
("name" . "mtakemi/xyzzy-tramp")
("author" . "mtakemi")
("url" . "https://github.com/mtakemi/xyzzy-tramp")
("description" . "xyzzy 0.2.2.300 以降 (派生版) の拡張 tramp")
("packages"
 (("name" . "tramp")
  ("version" . "1.0.1")
  ("time" . 4007786648)
  ("description" . "ssh、plink、Docker でつながる場所のファイルを、ローカルと同じように編集する")
  ("category" "File Systems" "Network")
  ("depends")
  ("changes" . "M-x shell で、ps などの出力が 80 桁で切れないように、バッファを表示する幅を接続先の端末に伝える (ウィンドウの幅にする設定は README の「シェルの幅を変える」)。シェルを開き直したとき、新しい出力が前の内容より前に入ることがあるのを直した。")
  ("notice" . "xyzzy 0.2.2.300 以降 (派生版) が必要です。
https://github.com/mtakemi/xyzzy
.xyzzy に (ni-autoload) を書いて、xyzzy を起動し直してください。")
  ("install-files"
   ("tramp/ni-autoload.l" . "site-lisp/ni-autoload/xyzzy-extensions/tramp.l")
   ("tramp/ni-install.l" . "site-lisp/tramp/")
   ("tramp/tramp-init.l" . "site-lisp/tramp/")
   ("tramp/tramp.l" . "site-lisp/tramp/")
   ("tramp/tramp-filer.l" . "site-lisp/tramp/")
   ("tramp/tramp-grep.l" . "site-lisp/tramp/")
   ("tramp/tramp-shell.l" . "site-lisp/tramp/")
   ("tramp/tramp-terminal.l" . "site-lisp/tramp/")
   ("LICENSE" . "site-lisp/tramp/")
   ("tramp/README.md" . "site-lisp/tramp/")
   ("tramp/REFERENCE.md" . "site-lisp/tramp/"))
  ("load-after-install" . "site-lisp/tramp/ni-install.l")))
