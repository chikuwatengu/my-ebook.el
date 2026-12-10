;;; my-ebook.el --- Non-destructive Org-to-LaTeX part builder -*- lexical-binding: t; -*-

;; Version: 0.3.1-alpha
;; Package-Requires: ((emacs "28.1") (org "9.5"))
;; Keywords: outlines, tex, wp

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

(defcustom my-ebook/parts-dir-suffix "-parts"
  "親 .tex のベース名に付与する、部品 .tex 出力先フォルダの接尾辞。"
  :type 'string
  :group 'my-ebook)

(defcustom my-ebook/default-main-tex-name "main.tex"
  "ファイル名が解決できない場合のフォールバック用親 LaTeX ファイル名。"
  :type 'string
  :group 'my-ebook)

(defcustom my-ebook/id-prefix "p-"
  "未設定の見出しに自動付与するランダムIDの接頭辞。"
  :type 'string
  :group 'my-ebook)

(defcustom my-ebook/tex-compiler "lualatex"
  "PDF コンパイル時に使用するデフォルトの TeX コンパイラコマンド名。"
  :type 'string
  :group 'my-ebook)

(defcustom my-ebook/enable-experimental-ruby-syntax nil
  "【実験的機能】非nilの場合、{{{r(...)}}} に加えて、
短縮記法 {r(...)} および青空文庫形式（｜親文字《ルビ》）の自動変換を有効にします。
※正規表現による前処理を行うため、特殊な記号やコードブロックと干渉するリスクがあります。"
  :type 'boolean
  :group 'my-ebook)

;;; ============================================================================
;;; 2. プロパティ取得・ID管理ユーティリティ
;;; ============================================================================

(defun my-ebook--get-property-flexible (pom prop-base-name)
  "見出し POM から、ハイフン/アンダースコアおよび大小文字の揺れを吸収してプロパティ値を取得する。"
  (let* ((us (char-to-string 95))
         (hyphen-name (replace-regexp-in-string us "-" prop-base-name))
         (under-name  (replace-regexp-in-string "-" us prop-base-name)))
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
        (goto-char (point-min))
        (unless (org-at-heading-p)
          (outline-next-heading))
        (while (and (not (eobp)) (org-at-heading-p))
          (let ((pom (point)))
            (if (my-ebook--headline-noexport-p pom)
                (org-end-of-subtree t t)
              (let ((id (my-ebook--get-property-flexible pom "my-ebook-id")))
                (when (and id (not (string-empty-p (string-trim id))))
                  (push (string-trim id) existing-ids)))
              (outline-next-heading))))
        (goto-char (point-min))
        (unless (org-at-heading-p)
          (outline-next-heading))
        (while (and (not (eobp)) (org-at-heading-p))
          (let ((pom (point)))
            (if (my-ebook--headline-noexport-p pom)
                (org-end-of-subtree t t)
              (let* ((level (org-outline-level))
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
                      entries))
              (goto-char pom)
              (outline-next-heading))))))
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
                             (if (org-at-heading-p)
                                 (point)
                               (if (outline-next-heading)
                                   (point)
                                 (point-max)))))
            (lines nil))
        (while (< (point) first-heading)
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (when (my-ebook--preamble-keyword-p line)
              (push line lines)))
          (forward-line 1))
        (mapconcat #'identity (nreverse lines) "\n")))))

(defun my-ebook--collect-footnote-definitions ()
  "元原稿のバッファ全体から、すべての脚注定義（[fn:label] ...）を抽出して結合文字列で返す。"
  (save-excursion
    (save-restriction
      (widen)
      (let ((ast (org-element-parse-buffer))
            (defs nil))
        (org-element-map ast 'footnote-definition
          (lambda (fn)
            (let ((beg (org-element-property :begin fn))
                  (end (org-element-property :end fn)))
              (push (string-trim-right (buffer-substring-no-properties beg end)) defs))))
        (mapconcat #'identity (nreverse defs) "\n\n")))))

(defun my-ebook--export-fragment-to-latex (org-fragment preamble-str footnotes-str orig-file orig-dir)
  "ORG-FRAGMENT を、PREAMBLE-STR と FOOTNOTES-STR を継承した隔離バッファ上で body-only の LaTeX に変換する。"
  (with-temp-buffer
    (setq default-directory orig-dir)
    (setq buffer-file-name orig-file)
    (unwind-protect
        (progn
          (insert preamble-str "\n\n" org-fragment)
          (when (and footnotes-str (not (string-empty-p footnotes-str)))
            (insert "\n\n" footnotes-str "\n"))
          (org-mode)
          (let ((org-export-show-temporary-export-buffer nil)
                (org-export-with-toc nil)
                (org-export-with-title nil))
            (string-trim (org-export-as 'latex nil nil t))))
      (setq buffer-file-name nil))))

(defun my-ebook--extract-headline-parts (pom preamble-str footnotes-str orig-file orig-dir)
  "見出し位置 POM の見出し文言と直下本文の LaTeX 変換結果をコンスセル (TITLE . BODY) で返す。"
  (save-excursion
    (goto-char pom)
    (let* ((raw-heading (org-get-heading t t t t))
           (title-tex (my-ebook--export-fragment-to-latex
                       raw-heading preamble-str footnotes-str orig-file orig-dir))
           (body-beg (save-excursion
                       (org-end-of-meta-data t)
                       (point)))
           (body-end (save-excursion
                       (goto-char pom)
                       (if (outline-next-heading)
                           (point)
                         (point-max))))
           (raw-body (if (< body-beg body-end)
                         (buffer-substring-no-properties body-beg body-end)
                       ""))
           (body-tex (if (string-empty-p (string-trim raw-body))
                         ""
                       (my-ebook--export-fragment-to-latex
                        raw-body preamble-str footnotes-str orig-file orig-dir))))
      (cons title-tex body-tex))))

;;; ============================================================================
;;; 4. ファイル名解決・マニフェスト（状態管理） ＆ 親 .tex ファイル生成
;;; ============================================================================

(defun my-ebook--sanitize-ascii-basename (name)
  "NAME から非ASCII文字（日本語等）を除去・整形して安全な英数字ベース名を返す。"
  (let* ((us (char-to-string 95))
         (ascii-only (replace-regexp-in-string (concat "[^a-zA-Z0-9" us "-]+") "-" name))
         (trimmed (string-trim ascii-only (concat "[-" us "]+") (concat "[-" us "]+"))))
    (if (string-empty-p trimmed)
        "my-ebook"
      trimmed)))

(defun my-ebook--resolve-main-tex-name (orig-file)
  "元原稿 ORIG-FILE から出力先の親 .tex ファイル名を決定する。"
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

(defun my-ebook--parts-rel-dir (main-tex-name)
  "MAIN-TEX-NAME に対応する部品フォルダ相対名を返す。"
  (concat (file-name-sans-extension main-tex-name) my-ebook/parts-dir-suffix))

(defun my-ebook--preamble-rel-path (main-tex-name)
  "MAIN-TEX-NAME に対応する動的プリアンブル部品の相対パスを返す。"
  (let ((base (file-name-sans-extension main-tex-name))
        (rel-dir (my-ebook--parts-rel-dir main-tex-name)))
    (format "%s/%s-preamble.tex" rel-dir base)))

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
    (insert ";; -*- mode: emacs-lisp; lexical-binding: t; -*-\n")
    (insert ";; Auto-generated by my-ebook.el. Tracks IDs already emitted to the main .tex file.\n")
    (insert ";; 削除した見出しを再度親 .tex に出力したい場合は、該当IDをこのリストから消してください。\n")
    (prin1 (delete-dups id-list) (current-buffer))
    (insert "\n")))

(defun my-ebook--level-to-roman (level)
  "見出し階層 LEVEL（1〜6）を LaTeX マクロ名用のローマ数字文字列に変換する。"
  (pcase level
    (1 "I")
    (2 "II")
    (3 "III")
    (4 "IV")
    (5 "V")
    (_ "VI")))

(defun my-ebook--format-main-tex-entry (entry parts-rel-dir)
  "見出しメタデータ ENTRY から、親 .tex に記述する見出し・本文読み込みブロックを生成する。"
  (let* ((bs (char-to-string 92))
         (id (plist-get entry :id))
         (level (plist-get entry :level))
         (roman (my-ebook--level-to-roman level))
         (title (plist-get entry :raw-title))
         (role (plist-get entry :role))
         (title-file (format "%s/%s_title.tex" parts-rel-dir id))
         (body-file  (format "%s/%s_body.tex" parts-rel-dir id)))
    (cond
     ((equal role "endnotes")
      (format "%% [%s] %s (Endnotes)\n%sebookUseTitle{%s}{%sebookEndnotes}\n"
              id title bs title-file bs))
     (t
      (format "%% [%s] %s\n%sebookUseTitle{%s}{%sebookH%s}\n%sinput{%s}\n"
              id title bs title-file bs roman bs body-file)))))

(defun my-ebook--get-layout-option ()
  "元原稿の #+MY_EBOOK_LAYOUT: キーワードから組版スタイルを取得する。"
  (let* ((us (char-to-string 95))
         (val (or (cadar (org-collect-keywords (list (concat "MY" us "EBOOK" us "LAYOUT"))))
                  (cadar (org-collect-keywords '("MY-EBOOK-LAYOUT"))))))
    (if (and val (not (string-empty-p (string-trim val))))
        (downcase (string-trim val))
      "yoko")))

(defun my-ebook--layout-to-documentclass-opts (layout)
  "LAYOUT 指定文字列を jlreq のオプション文字列に変換する。"
  (pcase layout
    ("book-yoko" "book,paper=a4")
    ("tate"      "report,tate,paper=a6")
    ("book-tate" "book,tate,paper=a6")
    (_           "report,paper=a4")))

(defun my-ebook--resolve-tex-compiler ()
  "元原稿の #+LATEX_COMPILER: または `my-ebook/tex-compiler' から使用するコンパイラ名を返す。"
  (let* ((us (char-to-string 95))
         (kw (cadar (org-collect-keywords (list (concat "LATEX" us "COMPILER"))))))
    (if (and kw (not (string-empty-p (string-trim kw))))
        (string-trim kw)
      my-ebook/tex-compiler)))

(defun my-ebook--write-auto-preamble (preamble-path entries layout)
  "動的プリアンブル部品ファイル（PREAMBLE-PATH）を書き出す。"
  (let* ((bs (char-to-string 92))
         (us (char-to-string 95))
         (doc-opts (my-ebook--layout-to-documentclass-opts layout))
         (has-endnotes (seq-some (lambda (e) (equal (plist-get e :role) "endnotes")) entries)))
    (with-temp-file preamble-path
      (insert "% Auto-generated dynamic preamble by my-ebook.el (v0.3.0-alpha)\n")
      (insert "% Org原稿側のキーワード・プロパティ変更に連動して自動更新されます。\n\n")
      (insert (format "%sdocumentclass[%s]{jlreq}\n" bs doc-opts))
      (insert bs "usepackage{graphicx}\n")
      (insert bs "usepackage{luatexja-ruby}\n")
      (insert bs "usepackage{hyperref}\n")
      (insert bs "usepackage{etoolbox}\n\n")
      (insert "% --- 見出し内のルビ等を PDF しおり（hyperref）で安全に文字列化する設定 ---\n")
      (insert bs "pdfstringdefDisableCommands{" bs "def" bs "ltjruby#1#2{#1}}\n\n")
      (insert "% --- タイトル部品ファイルを安全に展開して見出しコマンドへ渡すヘルパー ---\n")
      (insert bs "ExplSyntaxOn\n")
      (insert bs "NewDocumentCommand{" bs "ebookUseTitle}{ m m }{\n")
      (insert "  " bs "file" us "get:nnN { #1 } { } " bs "l" us "tmpa" us "tl\n")
      (insert "  " bs "exp" us "args:NV #2 " bs "l" us "tmpa" us "tl\n")
      (insert "}\n")
      (insert bs "ExplSyntaxOff\n\n")
      (insert "% --- 抽象見出しマクロのデフォルト定義 ---\n")
      (insert bs "providecommand{" bs "ebookHI}[1]{" bs "chapter{#1}}\n")
      (insert bs "providecommand{" bs "ebookHII}[1]{" bs "section{#1}}\n")
      (insert bs "providecommand{" bs "ebookHIII}[1]{" bs "subsection{#1}}\n")
      (insert bs "providecommand{" bs "ebookHIV}[1]{" bs "subsubsection{#1}}\n")
      (insert bs "providecommand{" bs "ebookHV}[1]{" bs "paragraph{#1}}\n")
      (insert bs "providecommand{" bs "ebookHVI}[1]{" bs "subparagraph{#1}}\n\n")
      (when has-endnotes
        (insert "% --- 巻末注（Endnotes）設定 ---\n")
        (insert bs "let" bs "footnote=" bs "endnote\n")
        (insert bs "jlreqsetup{endnote" us "position={}}\n")
        (insert bs "providecommand{" bs "ebookEndnotes}[1]{" bs "section*{#1}" bs "ifdef{" bs "theendnotes}{" bs "theendnotes}{}}\n")))))

(defun my-ebook--generate-initial-main-tex (main-tex-path doc-title doc-author entries parts-rel-dir preamble-rel-path compiler)
  "初回ビルド時、すぐに PDF コンパイル可能な親 .tex ファイル（MAIN-TEX-PATH）を生成する。"
  (let ((bs (char-to-string 92)))
    (with-temp-file main-tex-path
      (insert (format "%% !TEX program = %s\n" compiler))
      (insert "% Auto-generated initial template by my-ebook.el (v0.3.0-alpha)\n")
      (insert "% 以降はユーザーの好みで自由に編集・装飾してください（再ビルド時も上書きされません）。\n\n")
      (insert (format "%sinput{%s}\n\n" bs preamble-rel-path))
      (insert "% --- 独自のプリアンブル・見出し装飾は以下に追記 ---\n\n")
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
;;; 5. ルビ辞書検索 ＆ プロジェクト初期化（SETUPFILE ＆ ルビ辞書テンプレート生成）
;;; ============================================================================
(defun my-ebook--find-ruby-dict-file ()
  "現在の Org バッファの #+SETUPFILE: からルビ辞書ファイルの絶対パスを探して返す。"
  (org-with-wide-buffer
    (goto-char (point-min))
    (let ((found nil))
      (while (and (not found)
                  (re-search-forward "^[ \t]*#\\+SETUPFILE:[ \t]*\\(.+\\)$" nil t))
        (let ((candidate (expand-file-name (string-trim (match-string 1)))))
          (when (and (string-match-p "ルビ辞書\\.org\\'" candidate)
                     (file-exists-p candidate))
            (setq found candidate))))
      found)))

(defun my-ebook--lookup-ruby (key dict-filename backend)
  "DICT-FILENAME から KEY に対応する BACKEND（latex / html）用のルビ文字列を取得する。
新標準（= キー :: ...）と旧リスト形式（- キー :: ...）の両方に対応。"
  (save-match-data
    (let* ((dict-path
            (if (and dict-filename (file-exists-p dict-filename))
                dict-filename
              (org-with-wide-buffer
                (goto-char (point-min))
                (let ((found nil))
                  (while (and (not found)
                              (re-search-forward "^[ \t]*#\\+SETUPFILE:[ \t]*\\(.+\\)$" nil t))
                    (let ((candidate (expand-file-name (string-trim (match-string 1)))))
                      (when (and (string-match-p (regexp-quote (or dict-filename "ルビ辞書.org")) candidate)
                                 (file-exists-p candidate))
                        (setq found candidate))))
                  found))))
           (is-latex (org-export-derived-backend-p backend 'latex))
           (is-html  (org-export-derived-backend-p backend 'html))
           (label    (cond (is-latex "LATEX") (is-html "HTML") (t "TEXT")))
           (val      nil))
      (when (and dict-path (file-exists-p dict-path))
        (with-temp-buffer
          (insert-file-contents dict-path)
          (goto-char (point-min))
          (when (re-search-forward
                 (concat "^[ \t]*[=-][ \t]*" (regexp-quote key) "[ \t]*::[ \t]*\\(.+\\)$")
                 nil t)
            (let ((line (match-string 1)))
              (when (string-match (concat "\\$" label ":\\([^$\n]+\\)") line)
                (setq val (string-trim (match-string 1 line))))))))
      (cond
       ((and is-latex val) (format "@@latex:%s@@" val))
       ((and is-html val)  (format "@@html:%s@@" val))
       (val val)
       ((string-match "^\\([^_]+\\)_\\(.+\\)$" key)
        (format "%s(%s)" (match-string 1 key) (match-string 2 key)))
       (t key)))))

(defun my-ebook--write-ruby-dict-template (filepath)
  "FILEPATH に安全な「= キー ::」形式のルビ辞書テンプレートを書き出す。
1文字3文字ルビの位置ズレ防止解説、空条承太郎および織田作之助の全記述例を含む。"
  (let ((bs (char-to-string 92)))
    (with-temp-file filepath
      (insert "# -- mode: org; --\n")
      (insert "* ルビ辞書                                                         :ルビ辞書:\n\n")
      (insert "# ============================================================================\n")
      (insert "# ルビ辞書の書き方ルール（{{{r(...)}}} マクロ用）\n")
      (insert "# ============================================================================\n")
      (insert "# 基本書式: = キー :: $LATEX:LaTeXコマンド $HTML:HTMLタグ\n")
      (insert "# ※ Orgのプレーンリスト（- ）と構文が衝突するのを防ぐため、「= 」始まりを標準としています。\n")
      (insert "#    （後方互換として従来の「- キー :: ...」形式もそのまま認識されます）\n")
      (insert "# ※ 読みが自明である場合や、同じ漢字に複数のルビパターンを持たせたい場合は、\n")
      (insert "#    「親文字_よみ」だけでなく「親文字のみ」のキーも自由に登録できます。\n")
      (insert "# ※ 【重要Tips】jlreq（luatexja-ruby）では、1文字の漢字に3文字以上のルビ（「承」に「じょう」等）が\n")
      (insert "#    乗る熟語をまとめて書くと、均等割り付けの影響でルビの位置がズレることがあります。\n")
      (insert "#    そのような場合は、下記の例のように1文字ずつ区切って記述すると綺麗に揃います。\n")
      (insert "#\n")
      (insert "# 【記述例1：空条承太郎（1文字に3文字ルビ「じょう」を含む熟語の分割例）】\n")
      (insert (format "# = 空条承太郎_くうじょうじょうたろう :: $LATEX:%sltjruby{空}{くう}%sltjruby{条}{じょう}%sltjruby{承}{じょう}%sltjruby{太}{た}%sltjruby{郎}{ろう} $HTML:<ruby>空<rp>(</rp><rt>くう</rt><rp>)</rp>条<rp>(</rp><rt>じょう</rt><rp>)</rp>承<rp>(</rp><rt>じょう</rt><rp>)</rp>太<rp>(</rp><rt>た</rt><rp>)</rp>郎<rp>(</rp><rt>ろう</rt><rp>)</rp></ruby>\n" bs bs bs bs bs))
      (insert (format "# = 空条承太郎 :: $LATEX:%sltjruby{空}{くう}%sltjruby{条}{じょう}%sltjruby{承}{じょう}%sltjruby{太}{た}%sltjruby{郎}{ろう} $HTML:<ruby>空<rp>(</rp><rt>くう</rt><rp>)</rp>条<rp>(</rp><rt>じょう</rt><rp>)</rp>承<rp>(</rp><rt>じょう</rt><rp>)</rp>太<rp>(</rp><rt>た</rt><rp>)</rp>郎<rp>(</rp><rt>ろう</rt><rp>)</rp></ruby>\n" bs bs bs bs bs))
      (insert (format "# = 空条_クウジョウ :: $LATEX:%sltjruby{空}{クウ}%sltjruby{条}{ジョウ} $HTML:<ruby>空<rp>(</rp><rt>クウ</rt><rp>)</rp>条<rp>(</rp><rt>ジョウ</rt><rp>)</rp></ruby>\n" bs bs))
      (insert (format "# = 承太郎_ジョウタロウ :: $LATEX:%sltjruby{承}{ジョウ}%sltjruby{太}{タ}%sltjruby{郎}{ロウ} $HTML:<ruby>承<rp>(</rp><rt>ジョウ</rt><rp>)</rp>太<rp>(</rp><rt>タ</rt><rp>)</rp>郎<rp>(</rp><rt>ロウ</rt><rp>)</rp></ruby>\n" bs bs bs))
      (insert (format "# = 空_くう :: $LATEX:%sltjruby{空}{くう} $HTML:<ruby>空<rp>(</rp><rt>くう</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 条_じょう :: $LATEX:%sltjruby{条}{じょう} $HTML:<ruby>条<rp>(</rp><rt>じょう</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 承_じょう :: $LATEX:%sltjruby{承}{じょう} $HTML:<ruby>承<rp>(</rp><rt>じょう</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 太_た :: $LATEX:%sltjruby{太}{た} $HTML:<ruby>太<rp>(</rp><rt>た</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 郎_ろう :: $LATEX:%sltjruby{郎}{ろう} $HTML:<ruby>郎<rp>(</rp><rt>ろう</rt><rp>)</rp></ruby>\n" bs))
      (insert "#\n")
      (insert "# 【記述例2：織田作之助（略称読み「サク」等のバリエーションを含む全パターン）】\n")
      (insert (format "# = 織田作之助_おださくのすけ :: $LATEX:%sltjruby{織}{お}%sltjruby{田}{だ}%sltjruby{作}{さく}%sltjruby{之}{の}%sltjruby{助}{すけ} $HTML:<ruby>織<rp>(</rp><rt>お</rt><rp>)</rp>田<rp>(</rp><rt>だ</rt><rp>)</rp>作<rp>(</rp><rt>さく</rt><rp>)</rp>之<rp>(</rp><rt>の</rt><rp>)</rp>助<rp>(</rp><rt>すけ</rt><rp>)</rp></ruby>\n" bs bs bs bs bs))
      (insert (format "# = 織田作之助 :: $LATEX:%sltjruby{織}{お}%sltjruby{田}{だ}%sltjruby{作}{さく}%sltjruby{之}{の}%sltjruby{助}{すけ} $HTML:<ruby>織<rp>(</rp><rt>お</rt><rp>)</rp>田<rp>(</rp><rt>だ</rt><rp>)</rp>作<rp>(</rp><rt>さく</rt><rp>)</rp>之<rp>(</rp><rt>の</rt><rp>)</rp>助<rp>(</rp><rt>すけ</rt><rp>)</rp></ruby>\n" bs bs bs bs bs))
      (insert (format "# = 織田_オダ :: $LATEX:%sltjruby{織}{オ}%sltjruby{田}{ダ} $HTML:<ruby>織<rp>(</rp><rt>オ</rt><rp>)</rp>田<rp>(</rp><rt>ダ</rt><rp>)</rp></ruby>\n" bs bs))
      (insert (format "# = 作之助_サク :: $LATEX:%sltjruby{作之助}{サク} $HTML:<ruby>作之助<rp>(</rp><rt>サク</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 織_お :: $LATEX:%sltjruby{織}{お} $HTML:<ruby>織<rp>(</rp><rt>お</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 田_だ :: $LATEX:%sltjruby{田}{だ} $HTML:<ruby>田<rp>(</rp><rt>だ</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 作_さく :: $LATEX:%sltjruby{作}{さく} $HTML:<ruby>作<rp>(</rp><rt>さく</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 之_の :: $LATEX:%sltjruby{之}{の} $HTML:<ruby>之<rp>(</rp><rt>の</rt><rp>)</rp></ruby>\n" bs))
      (insert (format "# = 助_すけ :: $LATEX:%sltjruby{助}{すけ} $HTML:<ruby>助<rp>(</rp><rt>すけ</rt><rp>)</rp></ruby>\n" bs))
      (insert "# ============================================================================\n\n")
      (insert (format "= 線上_せんじょう :: $LATEX:%sltjruby{線}{せん}%sltjruby{上}{じょう} $HTML:<ruby>線<rp>(</rp><rt>せん</rt><rp>)</rp>上<rp>(</rp><rt>じょう</rt><rp>)</rp></ruby>\n" bs bs)))))

(defun my-ebook--write-setup-template (filepath)
  "FILEPATH に共通言語・マクロ設定（{{{noindent}}} 等）を書き出す。"
  (let ((bs (char-to-string 92)))
    (with-temp-file filepath
      (insert "# -- mode: org; --\n")
      (insert "* 組版・出力設定                                              :組版_出力設定:\n\n")
      (insert "** 共通言語・マクロ設定\n")
      (insert "#+LANGUAGE: ja\n\n")
      (insert "*** 行頭インデント解除マクロ（{{{noindent}}}）\n")
      (insert (format "#+MACRO: noindent @@latex:%snoindent@@ @@html:<span style=\"display:inline-block; text-indent:0;\">@@\n" bs)))))


;;;###autoload
(defun my-ebook/initialize ()
  "現在の Org 原稿向けに、組版スタイルの選択と SETUPFILE（組版設定・ルビ辞書）の初期生成を行う。"
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))
  (let* ((us (char-to-string 95))
         (orig-file (buffer-file-name))
         (orig-dir (file-name-directory orig-file))
         (orig-base (file-name-sans-extension (file-name-nondirectory orig-file)))
         (layout-choices '(("yoko (横書き・片面 / report A4)" . "yoko")
                           ("book-yoko (横書き・両面書籍 / book A4)" . "book-yoko")
                           ("tate (縦書き・片面 / report A6)" . "tate")
                           ("book-tate (縦書き・両面書籍 / book A6)" . "book-tate")))
         (picked-label (completing-read "組版スタイルを選択: " layout-choices nil t nil nil "yoko (横書き・片面 / report A4)"))
         (layout-val (cdr (assoc picked-label layout-choices)))
         (default-setup-name (format "%s%s組版%s出力設定.org" orig-base us us))
         (default-dict-name  (format "%s%sルビ辞書.org" orig-base us))
         (setup-name (read-string "組版・出力設定ファイル名: " default-setup-name nil default-setup-name))
         (dict-name  (read-string "ルビ辞書ファイル名: " default-dict-name nil default-dict-name))
         (setup-path (expand-file-name setup-name orig-dir))
         (dict-path  (expand-file-name dict-name orig-dir))
         (layout-kw  (concat "MY" us "EBOOK" us "LAYOUT")))
    (if (file-exists-p dict-path)
        (message "my-ebook: 既存のルビ辞書 %s をそのまま使用します。" dict-name)
      (my-ebook--write-ruby-dict-template dict-path))
    (if (file-exists-p setup-path)
        (message "my-ebook: 既存の組版設定 %s をそのまま使用します。" setup-name)
      (my-ebook--write-setup-template setup-path))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((header-end (save-excursion
                            (if (org-at-heading-p)
                                (point)
                              (if (outline-next-heading)
                                  (point)
                                (point-max))))))
          (goto-char header-end)
          (unless (save-excursion
                    (goto-char (point-min))
                    (re-search-forward (concat "^[ \t]*#\\+" layout-kw ":") header-end t))
            (insert (format "#+%s: %s\n" layout-kw layout-val)))
          (unless (save-excursion
                    (goto-char (point-min))
                    (search-forward dict-name header-end t))
            (insert (format "#+SETUPFILE: ./%s\n" dict-name)))
          (unless (save-excursion
                    (goto-char (point-min))
                    (search-forward setup-name header-end t))
            (insert (format "#+SETUPFILE: ./%s\n" setup-name))))))
    (save-buffer)
    (message "my-ebook: 初期化完了（組版: %s / 設定: %s / 辞書: %s）"
             layout-val setup-name dict-name)))

;;; ============================================================================
;;; 5.1. ルビ前処理フック（{{{r(...)}}} 標準対応 ＆ 実験的記法）
;;; ============================================================================

(defun my-ebook--in-verbatim-or-code-p ()
  "現在のカーソル位置がコードブロック・例示ブロック・コメント行の内部であれば非nilを返す。"
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (or (looking-at-p "^[ \t]*#\\(?:[ \t]\\|$\\)")
          (let ((case-fold-search t)
                (in-block nil))
            (save-excursion
              (while (re-search-backward "^[ \t]*#\\+\\(begin\\|end\\)_\\(src\\|example\\|export\\)" nil t)
                (when (string-equal (downcase (match-string 1)) "begin")
                  (setq in-block t))
                (goto-char (point-min))))
            in-block)))))

(defun my-ebook--preprocess-ruby (backend)
  "エクスポート直前フック:
1. 標準の {{{r(キー)}}} を常にルビ辞書から置換する。
2. `my-ebook/enable-experimental-ruby-syntax' が非nilの時のみ、
   短縮記法 {r(キー)} と青空文庫形式 ｜親文字《ルビ》 も変換する。"
  (let ((dict-file (my-ebook--find-ruby-dict-file))
        (is-latex (org-export-derived-backend-p backend 'latex))
        (is-html  (org-export-derived-backend-p backend 'html)))
    (save-excursion
      ;; 1. 標準記法 {{{r(キー)}}} の変換（常に有効・コードブロック外）
      (goto-char (point-min))
      (while (re-search-forward "{{{r(\\([^}\n]+\\))}}}" nil t)
        (unless (my-ebook--in-verbatim-or-code-p)
          (let* ((key (match-string 1))
                 (rep (my-ebook--lookup-ruby key dict-file backend)))
            (replace-match rep t t))))
      ;; 2. 実験的記法（フラグ有効時のみ）
      (when my-ebook/enable-experimental-ruby-syntax
        ;; 2a. 短縮記法 {r(キー)}
        (goto-char (point-min))
        (while (re-search-forward "{r(\\([^}\n]+\\))}" nil t)
          (let ((beg (match-beginning 0))
                (key (match-string 1)))
            (when (and (or (= beg (point-min))
                           (not (eq (char-before beg) ?\{)))
                       (not (my-ebook--in-verbatim-or-code-p)))
              (let ((rep (my-ebook--lookup-ruby key dict-file backend)))
                (replace-match rep t t)))))
        ;; 2b. 青空文庫形式 ｜親文字《ルビ》
        (goto-char (point-min))
        (while (re-search-forward "｜\\([^《\n]+?\\)《\\([^》\n]+?\\)》" nil t)
          (unless (my-ebook--in-verbatim-or-code-p)
            (let* ((base (match-string 1))
                   (ruby (match-string 2))
                   (rep (cond
                         (is-latex (format "@@latex:\\ltjruby{%s}{%s}@@" base ruby))
                         (is-html  (format "@@html:<ruby>%s<rp>(</rp><rt>%s</rt><rp>)</rp></ruby>@@" base ruby))
                         (t        (format "%s(%s)" base ruby)))))
              (replace-match rep t t))))))))

(add-hook 'org-export-before-parsing-functions #'my-ebook--preprocess-ruby)

;;; ============================================================================
;;; 6. インタラクティブ・コマンド（ユーザー向けエントリーポイント）
;;; ============================================================================

(defun my-ebook--build-parts-internal (orig-file orig-dir main-name entries)
  "ORIG-FILE から部品 .tex 群と動的プリアンブル部品を出力し、部品フォルダ相対名を返す。"
  (let* ((parts-rel-dir (my-ebook--parts-rel-dir main-name))
         (parts-dir (expand-file-name parts-rel-dir orig-dir))
         (preamble-rel-path (my-ebook--preamble-rel-path main-name))
         (preamble-path (expand-file-name preamble-rel-path orig-dir))
         (preamble-str (my-ebook--collect-file-preamble))
         (footnotes-str (my-ebook--collect-footnote-definitions))
         (layout (my-ebook--get-layout-option)))
    (unless (file-directory-p parts-dir)
      (make-directory parts-dir t))
    (dolist (entry entries)
      (let* ((id (plist-get entry :id))
             (pom (plist-get entry :pom))
             (extracted (my-ebook--extract-headline-parts
                         pom preamble-str footnotes-str orig-file orig-dir))
             (title-tex (car extracted))
             (body-tex (cdr extracted))
             (title-path (expand-file-name (format "%s_title.tex" id) parts-dir))
             (body-path  (expand-file-name (format "%s_body.tex" id) parts-dir)))
        (with-temp-file title-path
          (insert title-tex "%\n"))
        (with-temp-file body-path
          (insert body-tex "\n"))))
    (my-ebook--write-auto-preamble preamble-path entries layout)
    parts-rel-dir))

(defun my-ebook--append-entries-to-main (main-tex-path manifest-path recorded-ids new-entries parts-rel-dir)
  "NEW-ENTRIES を MAIN-TEX-PATH の end{document} 直前に追記し、MANIFEST-PATH を更新する。"
  (let* ((bs (char-to-string 92))
         (end-doc-str (concat bs "end{document}")))
    (with-temp-buffer
      (insert-file-contents main-tex-path)
      (goto-char (point-max))
      (if (search-backward end-doc-str nil t)
          (progn
            (beginning-of-line)
            (insert "\n% --- 新規追加された見出し ---\n")
            (dolist (entry new-entries)
              (insert (my-ebook--format-main-tex-entry entry parts-rel-dir) "\n"))
            (write-region (point-min) (point-max) main-tex-path nil 'silent)
            (my-ebook--write-manifest
             manifest-path
             (append recorded-ids (mapcar (lambda (e) (plist-get e :id)) new-entries))))
        (user-error "%s 内に %s が見つかりません"
                    (file-name-nondirectory main-tex-path) end-doc-str)))))

;;;###autoload
(defun my-ebook/build-tex-parts (&optional main-tex-filename)
  "現在の Org バッファから、見出しごとの部品 .tex ファイルと動的プリアンブル部品のみを生成・更新する。"
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))
  (let* ((orig-file (buffer-file-name))
         (orig-dir (file-name-directory orig-file))
         (main-name (or main-tex-filename (my-ebook--resolve-main-tex-name orig-file)))
         (entries (my-ebook--ensure-headline-ids))
         (parts-rel-dir (my-ebook--build-parts-internal orig-file orig-dir main-name entries)))
    (message "my-ebook: %s/ に部品ファイル(%d件)と動的プリアンブルを更新しました。"
             parts-rel-dir (length entries))
    entries))

;;;###autoload
(defun my-ebook/generate-main-tex (&optional main-tex-filename prompt-sync)
  "親 .tex ファイルの初回生成、またはマニフェストとの差分チェックを行う。"
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))
  (let* ((orig-file (buffer-file-name))
         (orig-dir (file-name-directory orig-file))
         (main-name (or main-tex-filename (my-ebook--resolve-main-tex-name orig-file)))
         (main-tex-path (expand-file-name main-name orig-dir))
         (parts-rel-dir (my-ebook--parts-rel-dir main-name))
         (preamble-rel-path (my-ebook--preamble-rel-path main-name))
         (manifest-path (my-ebook--manifest-path main-tex-path))
         (manifest-name (file-name-nondirectory manifest-path))
         (doc-title (cadar (org-collect-keywords '("TITLE"))))
         (doc-author (cadar (org-collect-keywords '("AUTHOR"))))
         (compiler (my-ebook--resolve-tex-compiler))
         (entries (my-ebook--ensure-headline-ids))
         (current-ids (mapcar (lambda (e) (plist-get e :id)) entries)))
    (if (not (file-exists-p main-tex-path))
        (progn
          (my-ebook--generate-initial-main-tex
           main-tex-path doc-title doc-author entries parts-rel-dir preamble-rel-path compiler)
          (my-ebook--write-manifest manifest-path current-ids)
          (message "my-ebook: %s/ に部品(%d件)を出力し、初期ファイル %s と %s を生成しました。"
                   parts-rel-dir (length entries) main-name manifest-name))
      (let* ((recorded-ids (my-ebook--read-manifest manifest-path))
             (new-entries (seq-remove (lambda (e)
                                        (member (plist-get e :id) recorded-ids))
                                      entries)))
        (if new-entries
            (if (and prompt-sync
                     (y-or-n-p (format "未配置の新規見出しが %d 件あります。%s の末尾に追記しますか？ "
                                       (length new-entries) main-name)))
                (progn
                  (my-ebook--append-entries-to-main
                   main-tex-path manifest-path recorded-ids new-entries parts-rel-dir)
                  (message "my-ebook: %s/ の部品を更新し、%d 件の新規見出しを %s に追記しました。"
                           parts-rel-dir (length new-entries) main-name))
              (message "my-ebook: %s/ の部品(%d件)を更新しました。%s に未配置の新規見出しが %d 件あります（M-x my-ebook/sync-new-entries で追記可能）。"
                       parts-rel-dir (length entries) main-name (length new-entries)))
          (message "my-ebook: %s/ の部品(%d件)を更新しました（%s は最新構成と同期済み・手編集保護中）。"
                   parts-rel-dir (length entries) main-name))))))

;;;###autoload
(defun my-ebook/compile-pdf (&optional main-tex-filename)
  "現在の Org 原稿に対応する親 .tex ファイルを TeX コンパイラで2回コンパイルし、PDF を生成する。"
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "このコマンドは Org-mode バッファでのみ実行できます"))
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))
  (let* ((orig-file (buffer-file-name))
         (orig-dir (file-name-directory orig-file))
         (main-name (or main-tex-filename (my-ebook--resolve-main-tex-name orig-file)))
         (main-tex-path (expand-file-name main-name orig-dir))
         (pdf-name (concat (file-name-sans-extension main-name) ".pdf"))
         (compiler (my-ebook--resolve-tex-compiler))
         (default-directory orig-dir))
    (unless (file-exists-p main-tex-path)
      (user-error "%s が見つかりません。先に M-x my-ebook を実行してください" main-name))
    (message "my-ebook: %s を %s でコンパイル中（1/2回目）..." main-name compiler)
    (let ((res1 (call-process compiler nil "*my-ebook-tex-compile*" nil
                              "-interaction=nonstopmode" "-synctex=1" main-name)))
      (if (not (zerop res1))
          (progn
            (pop-to-buffer "*my-ebook-tex-compile*")
            (error "my-ebook: %s コンパイル（1回目）でエラーが発生しました" compiler))
        (message "my-ebook: %s を %s でコンパイル中（2/2回目・目次反映）..." main-name compiler)
        (let ((res2 (call-process compiler nil "*my-ebook-tex-compile*" nil
                                  "-interaction=nonstopmode" "-synctex=1" main-name)))
          (if (not (zerop res2))
              (progn
                (pop-to-buffer "*my-ebook-tex-compile*")
                (error "my-ebook: %s コンパイル（2回目）でエラーが発生しました" compiler))
            (message "my-ebook: PDF %s の生成が完了しました。" pdf-name)
            (find-file-other-window pdf-name)))))))

;;;###autoload
(defun my-ebook (&optional compile-pdf main-tex-filename)
  "my-ebook.el のメイン・バッチコマンド。"
  (interactive "P")
  (let* ((orig-file (buffer-file-name))
         (orig-dir (and orig-file (file-name-directory orig-file)))
         (main-name (or main-tex-filename
                        (and orig-file (my-ebook--resolve-main-tex-name orig-file)))))
    (my-ebook/build-tex-parts main-name)
    (my-ebook/generate-main-tex main-name t)
    (when compile-pdf
      (my-ebook/compile-pdf main-name))))

;;;###autoload
(defun my-ebook/sync-new-entries (&optional main-tex-filename)
  "マニフェストに未登録の新規見出しだけを、親 .tex ファイルの end{document} 直前に追記する。"
  (interactive)
  (unless (buffer-file-name)
    (user-error "先に Org ファイルを保存してください"))
  (let* ((orig-file (buffer-file-name))
         (orig-dir (file-name-directory orig-file))
         (main-name (or main-tex-filename (my-ebook--resolve-main-tex-name orig-file)))
         (main-tex-path (expand-file-name main-name orig-dir))
         (parts-rel-dir (my-ebook--parts-rel-dir main-name))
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
      (my-ebook--append-entries-to-main
       main-tex-path manifest-path recorded-ids new-entries parts-rel-dir)
      (message "my-ebook: %d 件の新規見出しを %s に追記し、%s を更新しました。"
               (length new-entries) main-name (file-name-nondirectory manifest-path)))))

;;;###autoload
(defun my-ebook/set-role ()
  "カーソル位置の見出しに :my-ebook-role: プロパティを対話的に設定する。"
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
