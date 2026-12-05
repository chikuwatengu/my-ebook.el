  ;;; my-ebook.el --- Non-destructive Org-to-LaTeX part builder -*- lexical-binding: t; -*-

  ;; Version: 0.3.0-alpha
  ;; Package-Requires: ((emacs "28.1") (org "9.5"))
  ;; Keywords: outlines, tex, wp

                ;;; Commentary:
  ;;
  ;; =my-ebook.el= は、Org-mode で執筆した原稿（シングルソース）の自由度と、
  ;; LaTeX（.tex）による精密な組版・手動カスタマイズを両立させるための
  ;; ビルドシステムです。
  ;;
  ;; 従来の「1つの .org から完成品の .tex を毎回上書き生成する」方式とは異なり、
  ;; 原稿内の各見出しを「タイトル部品（<id>_title.tex）」と「本文部品（<id>_body.tex）」に
  ;; 分割して出力します。親となるメインの .tex ファイル（例: main.tex）は、
  ;; 初回生成後にユーザーが直接編集・装飾できるよう保護され、見出しの追加差分のみを
  ;; マニフェストファイル（<main>.manifest.el）で安全に追跡します。

      ;;; Code:

  (require 'cl-lib)
  (require 'org)
  (require 'org-element)
  (require 'ox-latex)

        ;;; ============================================================================
        ;;; 1. カスタマイズ変数（ユーザー設定項目）
        ;;; ============================================================================

  (defgroup my-ebook nil
    "Org-mode から分割された LaTeX 部品を生成するための設定群。"
    :group 'org-export
    :prefix "my-ebook/")

  (defcustom my-ebook/parts-dir-name "parts"
    "元原稿と同じディレクトリ内に作成される、部品 .tex ファイルの出力先フォルダ名。"
    :type 'string
    :group 'my-ebook)

  (defcustom my-ebook/default-main-tex-name "main.tex"
    "初回ビルド時に自動生成される親 LaTeX ファイルのデフォルト名。"
    :type 'string
    :group 'my-ebook)

  (defcustom my-ebook/id-prefix "p-"
    "未設定の見出しに自動付与するランダムIDの接頭辞。
                順番に依存しない識別子とするため、連番ではなくランダム英数字と組み合わされます。"
    :type 'string
    :group 'my-ebook)

          ;;; ============================================================================
          ;;; 2. プロパティ取得・ID管理ユーティリティ（入力の冗長性吸収）
          ;;; ============================================================================
  (defun my-ebook--get-property-flexible (pom prop-base-name)
    "見出し POM から、ハイフン/アンダースコアおよび大小文字の揺れを吸収してプロパティ値を取得する。"
    (let ((hyphen-name (replace-regexp-in-string "" "-" prop-base-name))
          (under-name  (replace-regexp-in-string "-" "" prop-base-name)))
      (or (org-entry-get pom hyphen-name nil)
          (org-entry-get pom under-name nil))))
  (defun my-ebook--generate-unique-id (existing-ids)
    "EXISTING-IDS と重複しない短いランダム英数字ID（例: p-8f3a）を生成する。"
    (let (candidate)
      (while (or (null candidate)
                 (member candidate existing-ids))
        (let ((hash (md5 (format "%s-%s-%s" (random) (float-time) (emacs-pid)))))
          (setq candidate (concat my-ebook/id-prefix (substring hash 0 4)))))
      candidate))
  (defun my-ebook--headline-noexport-p (pom)
    "見出し POM 自身に :noexport: タグが直接付いているか判定する（タグ継承は無視）。"
    (save-excursion
      (goto-char pom)
      (let ((tags (org-get-tags nil t)))
        (member "noexport" tags))))
  (defun my-ebook--ensure-headline-ids ()
    "現在の Org バッファ内の出力対象見出しを走査し、ID未設定の見出しに :my-ebook-id: を付与する。"
    (let ((existing-ids nil)
          (entries nil)
          (modified-p nil))
      (save-excursion
        (save-restriction
          (widen)
          ;; 第1パス: 既存IDの収集
          (goto-char (point-min))
          (while (re-search-forward "^\*+ " nil t)
            (let ((pom (line-beginning-position)))
              (if (my-ebook--headline-noexport-p pom)
          	(progn
          	  (goto-char pom)
          	  (org-end-of-subtree t t))
                (let ((id (my-ebook--get-property-flexible pom "my-ebook-id")))
          	(when (and id (not (string-empty-p (string-trim id))))
          	  (push (string-trim id) existing-ids))))))
          ;; 第2パス: 各見出しの走査とID付与
          (goto-char (point-min))
          (while (re-search-forward "^\+ " nil t)
            (let ((pom (line-beginning-position)))
              (if (my-ebook--headline-noexport-p pom)
          	(progn
          	  (goto-char pom)
          	  (org-end-of-subtree t t))
                (goto-char pom)
                (let ((level (org-outline-level))
          	    (raw-title (org-get-heading t t t t))
          	    (role (my-ebook--get-property-flexible pom "my-ebook-role"))
          	    (id (my-ebook--get-property-flexible pom "my-ebook-id")))
          	(when (or (null id) (string-empty-p (string-trim id)))
          	  (setq id (my-ebook--generate-unique-id existing-ids))
          	  (push id existing-ids)
          	  (org-entry-put pom "my-ebook-id" id)
          	  (setq modified-p t))
          	(push (list :id (string-trim id)
          		    :level level
          		    :raw-title raw-title
          		    :role (when role (downcase (string-trim role)))
          		    :pom pom)
          	      entries)
          	(goto-char pom)
          	(forward-line 1)))))))
      (when modified-p
        (save-buffer))
      (nreverse entries)))
;;; ============================================================================
;;; 3. 原稿ヘッダ継承 ＆ LaTeX 部品変換エンジン
;;; ============================================================================
(defun my-ebook--preamble-keyword-p (line)
"LINE が部品変換時に引き継ぐべき Org ヘッダキーワード行であれば非nilを返す。"
(let ((trimmed (downcase (string-trim-left line))))
(or (string-prefix-p "#+setupfile:" trimmed)
(string-prefix-p "#+macro:" trimmed)
(string-prefix-p "#+options:" trimmed)
(string-prefix-p "#+language:" trimmed)
(string-prefix-p "#+property:" trimmed))))
(defun my-ebook--collect-file-preamble ()
"元原稿のバッファ先頭（最初の見出しより前）から、マクロやSETUPFILE等の設定行を抽出する。"
(save-excursion
(save-restriction
(widen)
(goto-char (point-min))
(let ((first-heading (save-excursion
(if (re-search-forward "^\*+ " nil t)
(line-beginning-position)
(point-max))))
(lines nil))
(while (< (point) first-heading)
(let ((line (buffer-substring-no-properties
(line-beginning-position) (line-end-position))))
(when (my-ebook--preamble-keyword-p line)
(push line lines)))
(forward-line 1))
(mapconcat #'identity (nreverse lines) "\n")))))
(defun my-ebook--export-fragment-to-latex (org-fragment preamble-str orig-file orig-dir)
"ORG-FRAGMENT を、PREAMBLE-STR と元ファイルパスを継承した隔離バッファ上で body-only の LaTeX に変換する。"
(with-temp-buffer
(setq default-directory orig-dir)
(setq buffer-file-name orig-file)
(unwind-protect
(progn
(insert preamble-str "\n\n" org-fragment)
(org-mode)
(let ((org-export-show-temporary-export-buffer nil)
(org-export-with-toc nil)
(org-export-with-title nil))
(string-trim (org-export-as 'latex nil nil t))))
(setq buffer-file-name nil))))
(defun my-ebook--extract-headline-parts (pom preamble-str orig-file orig-dir)
"見出し位置 POM の見出し文言と直下本文の LaTeX 変換結果をコンスセル (TITLE . BODY) で返す。"
(save-excursion
(goto-char pom)
(let* ((raw-heading (org-get-heading t t t t))
(title-tex (my-ebook--export-fragment-to-latex raw-heading preamble-str orig-file orig-dir))
;; メタデータ（PROPERTIESやSCHEDULED等）の直後から本文開始
(body-beg (save-excursion
(org-end-of-meta-data t)
(point)))
;; 次の任意の見出し行（* で始まる行）の手前までを直下本文とする
(body-end (save-excursion
(goto-char pom)
(forward-line 1)
(if (re-search-forward "^\*+ " nil t)
(line-beginning-position)
(point-max))))
(raw-body (if (< body-beg body-end)
(buffer-substring-no-properties body-beg body-end)
""))
(body-tex (if (string-empty-p (string-trim raw-body))
""
(my-ebook--export-fragment-to-latex raw-body preamble-str orig-file orig-dir))))
(cons title-tex body-tex))))

    ;;; ============================================================================
    ;;; 4. ファイル名解決・マニフェスト（状態管理） ＆ 親 .tex ファイル生成
    ;;; ============================================================================
  (defun my-ebook--sanitize-ascii-basename (name)
    "NAME から非ASCII文字（日本語等）を除去・整形して安全な英数字ベース名を返す。"
    (let* ((ascii-only (replace-regexp-in-string "[^a-zA-Z0-9_-]+" "-" name))
    	 (trimmed (replace-regexp-in-string "\`[-]+\|[-]+\'" "" ascii-only)))
      (if (string-empty-p trimmed)
    	"my-ebook"
        trimmed)))
  (defun my-ebook--resolve-main-tex-name (orig-file)
    "元原稿 ORIG-FILE から出力先の親 .tex ファイル名を決定する。
    1. #+EXPORT_FILE_NAME: があれば確認なしでそのまま採用する。
    2. 未指定の場合は元ファイルのベース名を元に候補を作り、日本語が含まれる場合は
    英数字のみを抽出した代替案を提示した上で、対話的に確認・確定させる。"
    (let* ((export-kw (cadar (org-collect-keywords '("EXPORT_FILE_NAME"))))
    	 (final-base
    	  (if (and export-kw (not (string-empty-p (string-trim export-kw))))
    	      (file-name-sans-extension (file-name-nondirectory (string-trim export-kw)))
    	    (let* ((raw-base (file-name-sans-extension (file-name-nondirectory orig-file)))
    		   (has-non-ascii (string-match-p "[^\x00-\x7F]" raw-base))
    		   (suggested (if has-non-ascii
    				  (my-ebook--sanitize-ascii-basename raw-base)
    				raw-base))
    		   (prompt (if has-non-ascii
    			       (format "#+EXPORT_FILE_NAME が未指定です（日本語を含むため変更を推奨）。出力ファイル名 (デフォルト: %s.tex): "
    				       suggested)
    			     (format "#+EXPORT_FILE_NAME が未指定です。出力ファイル名 (デフォルト: %s.tex): "
    				     suggested)))
    		   (input (read-string prompt nil nil suggested)))
    	      (file-name-sans-extension (string-trim input))))))
      (concat final-base ".tex")))
  (defun my-ebook--manifest-path (main-tex-path)
    "MAIN-TEX-PATH に対応するマニフェストファイルのパスを返す。"
    (concat (file-name-sans-extension main-tex-path) ".manifest.el"))
  (defun my-ebook--read-manifest (manifest-file)
    "MANIFEST-FILE から出力済みIDのリストを読み込む。"
    (when (file-exists-p manifest-file)
      (with-temp-buffer
        (insert-file-contents manifest-file)
        (goto-char (point-min))
        (ignore-errors (read (current-buffer))))))
  (defun my-ebook--write-manifest (manifest-file id-list)
    "ID-LIST を MANIFEST-FILE に S式として保存する。"
    (with-temp-file manifest-file
      (insert ";; -- mode: emacs-lisp; lexical-binding: t; --\n")
      (insert ";; Auto-generated by my-ebook.el. Tracks IDs already emitted to the main .tex file.\n")
      (insert ";; 削除した見出しを再度 main.tex に出力したい場合は、該当IDをこのリストから消してください。\n")
      (prin1 (delete-dups id-list) (current-buffer))
      (insert "\n")))
  (defun my-ebook--format-main-tex-entry (entry parts-rel-dir)
    "見出しメタデータ ENTRY から、親 .tex に記述する input ブロック文字列を生成する。"
    (let* ((bs (char-to-string 92))
    	 (id (plist-get entry :id))
    	 (level (plist-get entry :level))
    	 (title (plist-get entry :raw-title))
    	 (role (plist-get entry :role))
    	 (title-file (format "%s/%s_title.tex" parts-rel-dir id))
    	 (body-file  (format "%s/%s_body.tex" parts-rel-dir id)))
      (cond
       ((equal role "endnotes")
        (format "%% [%s] %s (Endnotes)\n%sebookEndnotes{%sinput{%s}}\n"
    	      id title bs bs title-file))
       (t
        (format "%% [%s] %s\n%sebookH%d{%sinput{%s}}\n%sinput{%s}\n"
    	      id title bs level bs title-file bs body-file)))))
  (defun my-ebook--generate-initial-main-tex (main-tex-path doc-title doc-author entries parts-rel-dir)
    "初回ビルド時、すぐに PDF コンパイル可能な標準プリアンブル付きの MAIN-TEX-PATH を生成する。"
    (let ((bs (char-to-string 92)))
      (with-temp-file main-tex-path
        (insert "% !TEX program = lualatex\n")
        (insert "% Auto-generated initial template by my-ebook.el (v0.3.0-alfa)\n")
        (insert "% 以降はユーザーの好みで自由に編集・装飾してください（再ビルド時も上書きされません）。\n\n")
        (insert bs "documentclass[book,paper=a4]{jlreq}\n")
        (insert bs "usepackage{graphicx}\n")
        (insert bs "usepackage{luatexja-ruby}\n")
        (insert bs "usepackage{hyperref}\n")
        (insert bs "usepackage{etoolbox}\n\n")
        (insert "% --- 抽象見出しマクロのデフォルト定義（お使いのクラスや好みに合わせて変更可） ---\n")
        (insert bs "newcommand{" bs "ebookH1}[1]{" bs "chapter{#1}}\n")
        (insert bs "newcommand{" bs "ebookH2}[1]{" bs "section{#1}}\n")
        (insert bs "newcommand{" bs "ebookH3}[1]{" bs "subsection{#1}}\n")
        (insert bs "newcommand{" bs "ebookH4}[1]{" bs "subsubsection{#1}}\n")
        (insert bs "newcommand{" bs "ebookH5}[1]{" bs "paragraph{#1}}\n")
        (insert bs "newcommand{" bs "ebookH6}[1]{" bs "subparagraph{#1}}\n\n")
        (insert "% --- 巻末注（Endnotes）用マクロ ---\n")
        (insert "% ※ 巻末注を使う場合は以下の2行のコメントアウトを外してください\n")
        (insert "% " bs "let" bs "footnote=" bs "endnote\n")
        (insert "% " bs "jlreqsetup{endnote_position={}}\n")
        (insert bs "newcommand{" bs "ebookEndnotes}[1]{" bs "section*{#1}" bs "ifdef{" bs "theendnotes}{" bs "theendnotes}{}}\n\n")
        (insert (format "%stitle{%s}\n" bs (or doc-title "無題")))
        (insert (format "%sauthor{%s}\n" bs (or doc-author "")))
        (insert bs "date{" bs "today}\n\n")
        (insert bs "begin{document}\n\n")
        (insert bs "maketitle\n")
        (insert bs "tableofcontents\n\n")
        (dolist (entry entries)
    	(insert (my-ebook--format-main-tex-entry entry parts-rel-dir) "\n"))
        (insert bs "end{document}\n"))))
  ;;; ============================================================================
  ;;; 5. インタラクティブ・コマンド（ユーザー向けエントリーポイント）
  ;;; ============================================================================
  ;;;###autoload
  (defun my-ebook/build-tex-parts ()
    "現在の Org バッファから、見出しごとの部品 .tex ファイル（_title.tex, _body.tex）のみを一括生成・更新する。"
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
    (unless (buffer-file-name)
      (user-error "先に Org ファイルを保存してください"))
    (let* ((orig-file (buffer-file-name))
  	 (orig-dir (file-name-directory orig-file))
  	 (parts-dir (expand-file-name my-ebook/parts-dir-name orig-dir))
  	 (preamble-str (my-ebook--collect-file-preamble))
  	 (entries (my-ebook--ensure-headline-ids)))
      (unless (file-directory-p parts-dir)
        (make-directory parts-dir t))
      ;; 各見出しの title.tex と body.tex を書き出す
      (dolist (entry entries)
        (let* ((id (plist-get entry :id))
  	     (pom (plist-get entry :pom))
  	     (extracted (my-ebook--extract-headline-parts pom preamble-str orig-file orig-dir))
  	     (title-tex (car extracted))
  	     (body-tex (cdr extracted))
  	     (title-path (expand-file-name (format "%s_title.tex" id) parts-dir))
  	     (body-path  (expand-file-name (format "%s_body.tex" id) parts-dir)))
  	;; タイトル部品：コマンド引数内で余分な空白が入らないよう末尾に % を付与
  	(with-temp-file title-path
  	  (insert title-tex "%\n"))
  	;; 本文部品
  	(with-temp-file body-path
  	  (insert body-tex "\n"))))
      (message "my-ebook: 部品ファイル(%d件)を %s/ に更新しました。"
  	     (length entries) my-ebook/parts-dir-name)
      entries))
  ;;;###autoload
  (defun my-ebook/generate-main-tex (&optional main-tex-filename)
    "親 .tex ファイルの初回生成、またはマニフェストとの差分チェックを行う。
  MAIN-TEX-FILENAME が未指定の場合は #+EXPORT_FILE_NAME: または元ファイル名から自動決定する。"
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
    (unless (buffer-file-name)
      (user-error "先に Org ファイルを保存してください"))
    (let* ((orig-file (buffer-file-name))
  	 (orig-dir (file-name-directory orig-file))
  	 (main-name (or main-tex-filename (my-ebook--resolve-main-tex-name orig-file)))
  	 (main-tex-path (expand-file-name main-name orig-dir))
  	 (manifest-path (my-ebook--manifest-path main-tex-path))
  	 (doc-title (cadar (org-collect-keywords '("TITLE"))))
  	 (doc-author (cadar (org-collect-keywords '("AUTHOR"))))
  	 (entries (my-ebook--ensure-headline-ids))
  	 (current-ids (mapcar (lambda (e) (plist-get e :id)) entries)))
      (if (not (file-exists-p main-tex-path))
  	;; 初回生成: 親 .tex とマニフェストを新規作成
  	(progn
  	  (my-ebook--generate-initial-main-tex
  	   main-tex-path doc-title doc-author entries my-ebook/parts-dir-name)
  	  (my-ebook--write-manifest manifest-path current-ids)
  	  (message "my-ebook: 初期ファイル %s とマニフェストを生成しました。" main-name))
        ;; 2回目以降: マニフェストと照合し、新しく追加された見出しがないか確認
        (let* ((recorded-ids (my-ebook--read-manifest manifest-path))
  	     (new-entries (seq-remove (lambda (e)
  					(member (plist-get e :id) recorded-ids))
  				      entries)))
  	(if new-entries
  	    (message "my-ebook: 未配置の新規見出しが %d 件あります（M-x my-ebook/sync-new-entries で追記可能）。"
  		     (length new-entries))
  	  (message "my-ebook: %s は最新の見出し構成と同期済みです（手編集は保護されています）。"
  		   main-name))))))
  ;;;###autoload
  (defun my-ebook (&optional parts-only main-tex-filename)
    "my-ebook.el のメイン・バッチコマンド。
  通常実行（M-x my-ebook）では以下の2工程を順番に実行する：
  1. my-ebook/build-tex-parts'（部品 .tex の生成・更新） 2. my-ebook/generate-main-tex'（親 .tex の初回生成または新規見出しの照合）
  前置引数付き（C-u M-x my-ebook）で実行した場合は、1（部品生成）のみを実行する。"
    (interactive "P")
    (my-ebook/build-tex-parts)
    (unless parts-only
      (my-ebook/generate-main-tex main-tex-filename)))
  ;;;###autoload
  (defun my-ebook/sync-new-entries (&optional main-tex-filename)
    "マニフェストに未登録の新規見出しだけを、親 .tex ファイルの end{document} 直前に追記する。"
    (interactive)
    (unless (buffer-file-name)
      (user-error "先に Org ファイルを保存してください"))
    (let* ((bs (char-to-string 92))
  	 (end-doc-str (concat bs "end{document}"))
  	 (orig-file (buffer-file-name))
  	 (orig-dir (file-name-directory orig-file))
  	 (main-name (or main-tex-filename (my-ebook--resolve-main-tex-name orig-file)))
  	 (main-tex-path (expand-file-name main-name orig-dir))
  	 (manifest-path (my-ebook--manifest-path main-tex-path))
  	 (entries (my-ebook--ensure-headline-ids))
  	 (recorded-ids (my-ebook--read-manifest manifest-path))
  	 (new-entries (seq-remove (lambda (e)
  				    (member (plist-get e :id) recorded-ids))
  				  entries)))
      (unless (file-exists-p main-tex-path)
        (user-error "%s が見つかりません。先に M-x my-ebook を実行してください" main-name))
      (if (null new-entries)
  	(message "my-ebook: 追記すべき新規見出しはありません。")
        (with-temp-buffer
  	(insert-file-contents main-tex-path)
  	(goto-char (point-max))
  	(if (search-backward end-doc-str nil t)
  	    (progn
  	      (beginning-of-line)
  	      (insert "\n% --- 新規追加された見出し ---\n")
  	      (dolist (entry new-entries)
  		(insert (my-ebook--format-main-tex-entry entry my-ebook/parts-dir-name) "\n"))
  	      (write-region (point-min) (point-max) main-tex-path nil 'silent)
  	      (my-ebook--write-manifest
  	       manifest-path
  	       (append recorded-ids (mapcar (lambda (e) (plist-get e :id)) new-entries)))
  	      (message "my-ebook: %d 件の新規見出しを %s に追記しました。"
  		       (length new-entries) main-name))
  	  (user-error "%s 内に %s が見つかりません" main-name end-doc-str))))))
  ;;;###autoload
  (defun my-ebook/set-role ()
    "カーソル位置の見出しに `:my-ebook-role:' プロパティを対話的に設定する。"
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "Org-mode バッファで実行してください"))
    (let ((role (completing-read "役割を選択 (空欄で削除): "
  			       '("endnotes" "") nil nil)))
      (if (string-empty-p role)
  	(progn
  	  (org-entry-delete nil "my-ebook-role")
  	  (org-entry-delete nil "my_ebook_role")
  	  (message "my-ebook-role を削除しました。"))
        (org-entry-put nil "my-ebook-role" role)
        (message "my-ebook-role に %s を設定しました。" role))))
  (provide 'my-ebook)
  ;;; my-ebook.el ends here
