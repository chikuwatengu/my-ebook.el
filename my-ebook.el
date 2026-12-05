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
  "見出し POM から、ハイフン/アンダースコアおよび大小文字の揺れを吸収してプロパティ値を取得する。
Org-mode の `org-entry-get' は大小文字を区別しないため、ハイフン版とアンダースコア版の
両方を順に探索することで、ユーザーの記述の自由度を確保する。"
  (let ((hyphen-name (replace-regexp-in-string "_" "-" prop-base-name))
        (under-name  (replace-regexp-in-string "-" "_" prop-base-name)))
    (or (org-entry-get pom hyphen-name nil)
        (org-entry-get pom under-name nil))))

(defun my-ebook--generate-unique-id (existing-ids)
  "EXISTING-IDS と重複しない短いランダム英数字ID（例: \"p-8f3a\"）を生成する。"
  (let (candidate)
    (while (or (null candidate)
               (member candidate existing-ids))
      ;; 現在時刻と乱数からMD5ハッシュを作り、先頭4文字を抽出する
      (let ((hash (md5 (format "%s-%s-%s" (random) (float-time) (emacs-pid)))))
        (setq candidate (concat my-ebook/id-prefix (substring hash 0 4)))))
    candidate))

(defun my-ebook--ensure-headline-ids ()
  "現在の Org バッファ内の出力対象見出しを走査し、ID未設定の見出しに `:my-ebook-id:' を付与する。
`:noexport:' タグを持つ見出し（およびその配下）は処理対象から除外する。
戻り値として、バッファ内の全有効見出しのメタデータリスト（plistのリスト）を返す。"
  (let ((existing-ids nil)
        (entries nil)
        (modified-p nil))
    ;; 第1パス: すでに手動または自動で設定されているIDをすべて収集（重複防止）
    (org-map-entries
     (lambda ()
       (let ((id (my-ebook--get-property-flexible (point) "my-ebook-id")))
         (when (and id (not (string-empty-p (string-trim id))))
           (push (string-trim id) existing-ids))))
     "-noexport" 'file)

    ;; 第2パス: 各見出しの情報を収集し、IDがなければ新規発行して書き込む
    (org-map-entries
     (lambda ()
       (let* ((pom (point))
              (level (org-outline-level))
              (raw-title (org-get-heading t t t t))
              (role (my-ebook--get-property-flexible pom "my-ebook-role"))
              (id (my-ebook--get-property-flexible pom "my-ebook-id")))
         (when (or (null id) (string-empty-p (string-trim id)))
           (setq id (my-ebook--generate-unique-id existing-ids))
           (push id existing-ids)
           ;; 標準表記である小文字＋ハイフン（:my-ebook-id:）で安全に書き込む
           (org-entry-put pom "my-ebook-id" id)
           (setq modified-p t))
         (push (list :id (string-trim id)
                     :level level
                     :raw-title raw-title
                     :role (when role (downcase (string-trim role)))
                     :pom pom)
               entries)))
     "-noexport" 'file)

    ;; IDを新規付与した場合は、元原稿を静かに保存してIDを確定させる
    (when modified-p
      (save-buffer))
    (nreverse entries)))

;;; ============================================================================
;;; 3. 原稿ヘッダ継承 ＆ LaTeX 部品変換エンジン
;;; ============================================================================

(defun my-ebook--collect-file-preamble ()
  "元原稿のバッファ先頭（最初の見出しより前）から、マクロやSETUPFILE等の設定行を抽出する。
これにより、個別の見出しを切り出して一時バッファで LaTeX 変換する際にも、
外部のルビ辞書（#+SETUPFILE）やカスタムマクロ（#+MACRO）が正しく展開される。"
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((first-heading (save-excursion
                             (if (re-search-forward "^\\*+ " nil t)
                                 (line-beginning-position)
                               (point-max))))
            (lines nil))
        (while (< (point) first-heading)
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            ;; LaTeX出力結果に直接混入する #+LATEX: や #+LATEX_HEADER: は除外し、
            ;; SETUPFILE, MACRO, OPTIONS, LANGUAGE 等の解析用キーワードのみを引き継ぐ
            (when (string-match-p "^[ \t]*#\\+\\(SETUPFILE\\|MACRO\\|OPTIONS\\|LANGUAGE\\|PROPERTY\\):" line)
              (push line lines)))
          (forward-line 1))
        (mapconcat #'identity (nreverse lines) "\n")))))

(defun my-ebook--export-fragment-to-latex (org-fragment preamble-str orig-dir)
  "ORG-FRAGMENT（Org記法の文字列）を、PREAMBLE-STR を継承した隔離バッファ上で
body-only の LaTeX コードに変換して返す。ORIG-DIR をカレントディレクトリとして設定することで、
相対パスの SETUPFILE やファイル参照が迷子になるのを防ぐ。"
  (with-temp-buffer
    (setq default-directory orig-dir)
    (insert preamble-str "\n\n" org-fragment)
    (org-mode)
    ;; マクロ展開と LaTeX 変換を実行（非同期なし、サブツリーなし、不可視なし、body-only=t）
    (let ((org-export-show-temporary-export-buffer nil)
          ;; 部品単体のエクスポート時は目次やタイトルを自動生成させない
          (org-export-with-toc nil)
          (org-export-with-title nil))
      (string-trim (org-export-as 'latex nil nil t)))))

(defun my-ebook--extract-headline-parts (pom preamble-str orig-dir)
  "見出し位置 POM の「見出し文言（タイトル）のLaTeX変換結果」と
「直下本文（子見出しの手前まで）のLaTeX変換結果」をコンスセル (TITLE-TEX . BODY-TEX) で返す。"
  (save-excursion
    (goto-char pom)
    ;; 1. 見出しタイトルの抽出（タグやTODOキーワードを除いた見出し文字列）
    (let* ((raw-heading (org-get-heading t t t t))
           (title-tex (my-ebook--export-fragment-to-latex raw-heading preamble-str orig-dir))
           ;; 2. 直下本文の範囲を特定（見出し行＋プロパティドロワーの直後から、次の任意の見出しの手前まで）
           (body-beg (save-excursion
                       (org-end-of-meta-data t)
                       (point)))
           (body-end (save-excursion
                       (forward-line 1)
                       (if (re-search-forward "^\\*+ " nil t)
                           (line-beginning-position)
                         (point-max))))
           (raw-body (if (< body-beg body-end)
                         (buffer-substring-no-properties body-beg body-end)
                       ""))
           (body-tex (if (string-empty-p (string-trim raw-body))
                         ""
                       (my-ebook--export-fragment-to-latex raw-body preamble-str orig-dir))))
      (cons title-tex body-tex))))

;;; ============================================================================
;;; 4. マニフェスト（状態管理） ＆ 親 .tex ファイル生成
;;; ============================================================================

(defun my-ebook--manifest-path (main-tex-path)
  "MAIN-TEX-PATH（例: /path/to/main.tex）に対応するマニフェストファイルのパスを返す。"
  (concat (file-name-sans-extension main-tex-path) ".manifest.el"))

(defun my-ebook--read-manifest (manifest-file)
  "MANIFEST-FILE から出力済みIDのリストを読み込む。存在しなければ nil を返す。"
  (when (file-exists-p manifest-file)
    (with-temp-buffer
      (insert-file-contents manifest-file)
      (goto-char (point-min))
      (ignore-errors (read (current-buffer))))))

(defun my-ebook--write-manifest (manifest-file id-list)
  "ID-LIST を MANIFEST-FILE に S式として保存する。"
  (with-temp-file manifest-file
    (insert ";; -*- mode: emacs-lisp; lexical-binding: t; -*-\n")
    (insert ";; Auto-generated by my-ebook.el. Tracks IDs already emitted to the main .tex file.\n")
    (prin1 (delete-dups id-list) (current-buffer))
    (insert "\n")))

(defun my-ebook--format-main-tex-entry (entry parts-rel-dir)
  "見出しメタデータ ENTRY から、親 .tex に記述する \\input ブロック文字列を生成する。"
  (let* ((id (plist-get entry :id))
         (level (plist-get entry :level))
         (title (plist-get entry :raw-title))
         (role (plist-get entry :role))
         (title-file (format "%s/%s_title.tex" parts-rel-dir id))
         (body-file  (format "%s/%s_body.tex" parts-rel-dir id)))
    (cond
     ;; 役割が endnotes（巻末注）に指定されている場合
     ((equal role "endnotes")
      (format "%% [%s] %s (Endnotes)\n\\ebookEndnotes{\\input{%s}}\n"
              id title title-file))
     ;; 通常の見出し＋本文の場合
     (t
      (format "%% [%s] %s\n\\ebookH%d{\\input{%s}}\n\\input{%s}\n"
              id title level title-file body-file)))))

(defun my-ebook--generate-initial-main-tex (main-tex-path doc-title doc-author entries parts-rel-dir)
  "初回ビルド時、すぐに PDF コンパイル可能な標準プリアンブル付きの MAIN-TEX-PATH を生成する。"
  (with-temp-file main-tex-path
    (insert "% !TEX program = lualatex\n")
    (insert "% Auto-generated initial template by my-ebook.el (v0.3.0-alpha)\n")
    (insert "% 以降はユーザーの好みで自由に編集・装飾してください（再ビルド時も上書きされません）。\n\n")
    (insert "\\documentclass[book,paper=a4]{jlreq}\n")
    (insert "\\usepackage{graphicx}\n")
    (insert "\\usepackage{luatexja-ruby}\n")
    (insert "\\usepackage{hyperref}\n")
    (insert "\\usepackage{etoolbox}\n\n")
    (insert "% --- 抽象見出しマクロのデフォルト定義（お使いのクラスや好みに合わせて変更可） ---\n")
    (insert "\\newcommand{\\ebookH1}[1]{\\chapter{#1}}\n")
    (insert "\\newcommand{\\ebookH2}[1]{\\section{#1}}\n")
    (insert "\\newcommand{\\ebookH3}[1]{\\subsection{#1}}\n")
    (insert "\\newcommand{\\ebookH4}[1]{\\subsubsection{#1}}\n")
    (insert "\\newcommand{\\ebookH5}[1]{\\paragraph{#1}}\n")
    (insert "\\newcommand{\\ebookH6}[1]{\\subparagraph{#1}}\n\n")
    (insert "% --- 巻末注（Endnotes）用マクロ ---\n")
    (insert "% ※ 巻末注を使う場合は以下の2行のコメントアウトを外してください\n")
    (insert "% \let\footnote=\endnote\n")
    (insert "% \jlreqsetup{endnote_position={}}\n")
    (insert "\newcommand{\ebookEndnotes}[1]{\section*{#1}\ifdef{\theendnotes}{\theendnotes}{}}\n\n")
    (insert (format "\title{%s}\n" (or doc-title "無題")))
    (insert (format "\author{%s}\n" (or doc-author "")))
    (insert "\date{\today}\n\n")
    (insert "\begin{document}\n\n")
    (insert "\maketitle\n")
    (insert "\tableofcontents\n\n")
    (dolist (entry entries)
      (insert (my-ebook--format-main-tex-entry entry parts-rel-dir) "\n"))
    (insert "\end{document}\n")))
;;; ============================================================================
;;; 5. インタラクティブ・コマンド（ユーザー向けエントリーポイント）
;;; ============================================================================
;;;###autoload
(defun my-ebook/build-tex-parts (&optional main-tex-filename)
  "現在の Org バッファから、見出しごとの部品 .tex ファイルを一括生成・更新する。
MAIN-TEX-FILENAME が未指定の場合は `my-ebook/default-main-tex-name'（デフォルト: main.tex）を使用する。
• 部品ファイル（parts/_title.tex, parts/_body.tex）は常に最新内容で上書きされる。
• 親 .tex ファイルが存在しない場合は初回テンプレートを生成し、マニフェストに記録する。
• 親 .tex ファイルが既に存在する場合はユーザーの手編集を保護し、未登録の新規IDがあれば通知する。"
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))(let* ((orig-file (buffer-file-name))
							      (orig-dir (file-name-directory orig-file))
							      (parts-dir (expand-file-name my-ebook/parts-dir-name orig-dir))
							      (main-name (or main-tex-filename my-ebook/default-main-tex-name))
							      (main-tex-path (expand-file-name main-name orig-dir))
							      (manifest-path (my-ebook--manifest-path main-tex-path))
							      (preamble-str (my-ebook--collect-file-preamble))
							      (doc-title (cadar (org-collect-keywords '("TITLE"))))
							      (doc-author (cadar (org-collect-keywords '("AUTHOR"))))
							      (entries (my-ebook--ensure-headline-ids)))(unless (file-directory-p parts-dir)
							      (make-directory parts-dir t));; 各見出しの title.tex と body.tex を書き出す
    (dolist (entry entries)
      (let* ((id (plist-get entry :id))
	     (pom (plist-get entry :pom))
	     (extracted (my-ebook--extract-headline-parts pom preamble-str orig-dir))
	     (title-tex (car extracted))
	     (body-tex (cdr extracted))
	     (title-path (expand-file-name (format "%s_title.tex" id) parts-dir))
	     (body-path  (expand-file-name (format "%s_body.tex" id) parts-dir)))
	;; タイトル部品: コマンド引数（\section{\input{...}}）内で余分な空白が入らないよう末尾に % を付与
	(with-temp-file title-path
	  (insert title-tex "%\n"))
	;; 本文部品
	(with-temp-file body-path
	  (insert body-tex "\n"))));; 親 .tex とマニフェストの処理
    (let ((current-ids (mapcar (lambda (e) (plist-get e :id)) entries)))
      (if (not (file-exists-p main-tex-path))
	  ;; 初回生成: main.tex とマニフェストを新規作成
	  (progn
	    (my-ebook--generate-initial-main-tex
	     main-tex-path doc-title doc-author entries my-ebook/parts-dir-name)
	    (my-ebook--write-manifest manifest-path current-ids)
	    (message "my-ebook: 部品(%d件)と初期ファイル %s を生成しました。"
		     (length entries) main-name))
	;; 2回目以降: マニフェストと照合し、新しく追加された見出しがないか確認
	(let* ((recorded-ids (my-ebook--read-manifest manifest-path))
	       (new-entries (seq-remove (lambda (e)
					  (member (plist-get e :id) recorded-ids))
					entries)))
	  (if new-entries
	      (message "my-ebook: 部品を更新しました。未配置の新規見出しが %d 件あります（M-x my-ebook/sync-new-entries で追記可能）。"
		       (length new-entries))
	    (message "my-ebook: 部品(%d件)を最新に更新しました（%s は保護されています）。"
		     (length entries) main-name)))))))
;;;###autoload
(defun my-ebook/sync-new-entries (&optional main-tex-filename)
  "マニフェストに未登録の新規見出しだけを、親 .tex ファイルの \end{document} 直前に追記する。"
  (interactive)
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))
  (let* ((orig-dir (file-name-directory (buffer-file-name)))
	 (main-name (or main-tex-filename my-ebook/default-main-tex-name))
	 (main-tex-path (expand-file-name main-name orig-dir))
	 (manifest-path (my-ebook--manifest-path main-tex-path))
	 (entries (my-ebook--ensure-headline-ids))
	 (recorded-ids (my-ebook--read-manifest manifest-path))
	 (new-entries (seq-remove (lambda (e)
				    (member (plist-get e :id) recorded-ids))
				  entries)))
    (unless (file-exists-p main-tex-path)
      (user-error "%s が見つかりません。先に my-ebook/build-tex-parts を実行してください" main-name))
    (if (null new-entries)
	(message "my-ebook: 追記すべき新規見出しはありません。")
      (with-temp-buffer
	(insert-file-contents main-tex-path)
	(goto-char (point-max))
	(if (re-search-backward "^[ \t]*\\end{document}" nil t)
	    (progn
	      (insert "\n% --- 新規追加された見出し ---\n")
	      (dolist (entry new-entries)
		(insert (my-ebook--format-main-tex-entry entry my-ebook/parts-dir-name) "\n"))
	      (write-region (point-min) (point-max) main-tex-path nil 'silent)
	      (my-ebook--write-manifest
	       manifest-path
	       (append recorded-ids (mapcar (lambda (e) (plist-get e :id)) new-entries)))
	      (message "my-ebook: %d 件の新規見出しを %s に追記しました。"
		       (length new-entries) main-name))
	  (user-error "%s 内に \end{document} が見つかりません" main-name))))))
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
      (message "my-ebook-role に "%s" を設定しました。" role))))
(provide 'my-ebook)
;;; my-ebook.el ends here
