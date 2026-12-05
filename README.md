,# 📚 my-ebook.el
,# Non-destructive Org-to-LaTeX part builder for Emacs ✨

,# 📖 概要 / Overview

my-ebook.el は、Emacs の *Org-mode* で執筆した原稿（シングルソース）の自由度と、*LaTeX (=.tex=)* による精密な組版・手動デザインを両立させるための、非破壊ビルドシステムです 🚀

従来の「1つの =.org= ファイルから完成品の =.tex= を毎回丸ごと上書き生成する」ワークフローでは、=.tex= 側で凝った装飾やレイアウトを手書きしても、次に原稿を修正して再エクスポートした瞬間にすべて上書きされて消えてしまいます 😱

=my-ebook.el= はこの問題を根本から解決します。

**「文章の執筆は Org-mode で軽快に。組版とデザインは LaTeX で自由自在に。」** 🎨✒️

---

,# ✨ 主な特徴 / Key Features

- 🧩 *見出し・本文の自動パーツ分割（Modular Parts）*
  - 原稿内の各見出しを「タイトル文言だけの =.tex=（=<id>_title.tex=）」と「本文だけの =.tex=（=<id>_body.tex=）」に自動分割して出力します。
  - タイトル部品には純粋な文字列のみが入るため、=\section{\myFancyBox{\input{...}}}= のように任意の LaTeX 装飾コマンドの内側に自由にはめ込めます。
- 🛡️ *親 =.tex= ファイルの非破壊保護（Non-destructive）*
  - 親となる =main.tex= は初回ビルド時のみ自動生成され、2回目以降は**一切上書きされません**。
  - あなたが =main.tex= に書き加えた独自のレイアウトや装飾、画像差し替えは安全に保護されつつ、Org 原稿の文章修正だけが即座に反映されます。
- 🔀 *順番の入れ替えに強いランダムID管理*
  - 連番ではなく、順番に依存しない短いランダム英数字ID（例: =p-8f3a=）を =:my-ebook-id:= プロパティに自動付与します。見出しの順番を入れ替えても番号の逆転や参照ズレが起きません。
- 📋 *マニフェストによるスマートな差分追跡*
  - =main.manifest.el= で出力済みIDの履歴を管理。あなたが =main.tex= から不要な見出しを削除・差し替えしても勝手に復活せず、新しく追加した見出しだけを安全に追記できます。
- 🌐 *シングルソース・マルチアウトプット対応*
  - 元原稿（=.org=）に LaTeX 専用のレイアウト命令を大量に埋め込む必要がないため、Zola や Hugo などの静的サイトジェネレーター（SSG）向け出力とも綺麗に共存できます。
- 🎛️ *柔軟で寛容なプロパティ入力（UI設計）*
  - プロパティ名は =:my-ebook-id:= を標準としつつ、大文字・小文字やハイフン・アンダースコアの揺れ（=:MY_EBOOK_ID:=, =:my_ebook_id:=, =:MY-EBOOK-ID:=）をすべて許容します。

---

,# 🏗️ 仕組みとディレクトリ構成 / Architecture

元原稿（例: =book.org=）に対してビルドを実行すると、以下のような構成が生成されます。

#+begin_src text
project-dir/
├── book.org               # ✍️ 【元原稿】あなたが執筆・編集するファイル
├── main.tex               # 🎨 【親TeX】初回のみ自動生成。以降はあなたが自由に装飾・編集
├── main.manifest.el       # 🧠 【状態管理】main.tex へ出力済みのID履歴（自動管理）
└── parts/                 # 📦 【部品フォルダ】再ビルドのたびに最新内容で自動更新
    ├── p-8f3a_title.tex   #    └ 見出しの文言のみ（末尾 % 止め）
    └── p-8f3a_body.tex    #    └ その見出し直下の本文のみ
#+end_src

---

,# ⚙️ インストールと設定 / Installation

1. my-ebook.el をロードパスの通ったディレクトリ（例: =~/.emacs.d/user-lisp/=）に配置します。
2. =init.el=（または =init.org=）に以下を追記します。

※ 本パッケージはユーザーのキーマップを汚染しないよう、デフォルトのキーバインドを定義していません。お好みのキーを割り当ててご使用ください ⌨️

#+begin_src emacs-lisp
(use-package my-ebook
  :ensure nil
  :straight nil
  :load-path "~/.emacs.d/user-lisp"
  :commands (my-ebook/build-tex-parts
             my-ebook/sync-new-entries
             my-ebook/set-role)
  :bind (:map org-mode-map
              ("C-c m b" . my-ebook/build-tex-parts)
              ("C-c m s" . my-ebook/sync-new-entries)
              ("C-c m r" . my-ebook/set-role)))
#+end_src

---

,# 🚀 使い方 / Usage

** 1. 原稿を書く ✍️
普段通りに Org-mode で見出しと本文を書きます。
- 出力から除外したいメモや設定ツリーには =:noexport:= タグを付けます。
- 巻末注（Endnotes）を出力したい見出しには、カーソルを置いて =M-x my-ebook/set-role= を実行し、=endnotes= を選択します（プロパティドロワー内に =:my-ebook-role: endnotes= が設定されるため、Web/Markdown 側へのエクスポートにも悪影響を与えません）。

** 2. 部品をビルドする 🔨
Org バッファを開いた状態で =M-x my-ebook/build-tex-parts= を実行します。
- 未設定の見出しに =:my-ebook-id: p-xxxx= が自動付与されます。
- =parts/= フォルダに各見出しの =_title.tex= と =_body.tex= が書き出されます。
- 初回のみ、すぐに LuaLaTeX でコンパイル可能な =main.tex= が自動生成されます。

** 3. =main.tex= を自由にカスタマイズする 🎨
生成された =main.tex= を開き、お好みの組版・装飾を施します。

プリアンブルには階層ごとの抽象マクロが用意されているため、一括装飾も個別装飾も自由自在です：

#+begin_src latex
% 階層ごとの一括デザイン変更（プリアンブルで定義）
\newcommand{\ebookH1}[1]{\chapter{#1}}
\newcommand{\ebookH2}[1]{\section{#1}}

% 特定の見出しだけ個別に装飾コマンドで囲む例
\section{\mySpecialOrnament{\input{parts/p-8f3a_title.tex}}}
\input{parts/p-8f3a_body.tex}
#+end_src

** 4. 新しい見出しを追加したとき 🔄
執筆を進める中で新しい章や節を追加した場合は、以下の2ステップで反映します。
1. =M-x my-ebook/build-tex-parts= で新しい部品ファイルを生成。
2. =M-x my-ebook/sync-new-entries= で、まだ =main.tex= に配置されていない新規見出しだけを =\end{document}= の直前に追記。

---

,# 🗺️ ロードマップ / Roadmap

- [X] =v0.3.0-alpha=: 非破壊パーツ分割ビルド、ランダムID自動付与、マニフェスト差分管理の基本実装
- [ ] カスタム出力ファイル名（複数エディション・判型別 =main_a6.tex= / =main_a4.tex= 等）の対話的選択
- [ ] アセット（画像等）の自動収集・パス正規化オプション
- [ ] セパレータやインデント等の汎用組版プリセットの拡充

---

,# 📄 ライセンス / License

現在は初期アルファ開発段階のため、すべての権利を留保しています（オープンソースライセンスおよび配布条件については今後のリリースで公開予定です）。 All rights reserved (Proprietary during early alpha development). Licensing terms for open-source / distribution will be announced in future releases.
