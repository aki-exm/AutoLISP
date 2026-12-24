;|
  PLPT.lsp - ポリライン頂点ラベル作成スクリプト
  
  概要:
  選択したポリラインの各頂点に点(POINT)を挿入し、
  その右上に「任意のプレフィックス + 頂点番号」のテキストを記述します。
|;

(defun c:PLPT (/ doc target-space oldos oldecho ent data elev prefix pts p text-p i text-h text-style-h *error* undo_started)
  (vl-load-com)

  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (if (and undo_started doc)
      (progn
        (vla-EndUndoMark doc)
        (setq undo_started nil)
      )
    )
    (if oldos (setvar "OSMODE" oldos))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq target-space (vla-get-Block (vla-get-ActiveLayout doc)))

  ;; システム変数の保存
  (setq oldos (getvar "OSMODE"))
  (setq oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 1. ポリラインの選択
  (setq ent (car (entsel "\nポリラインを選択してください: ")))

  (if (and ent (= (cdr (assoc 0 (setq data (entget ent)))) "LWPOLYLINE"))
    (progn
      ;; 2. 接頭辞の入力
      (setq prefix (getstring t "\n点名のプレフィックスを入力してください (例: No.): "))

      ;; 3. 頂点座標の抽出（標高・OCS->WCS変換対応）
      (setq elev (if (assoc 38 data) (cdr (assoc 38 data)) 0.0))
      (setq pts '())
      (foreach x data
        (if (= (car x) 10)
          (setq pts (cons (trans (list (cadr x) (caddr x) elev) ent 0) pts))
        )
      )
      (setq pts (reverse pts)) ;; 頂点の順序を修正

      ;; 4. 点とテキストの作成（WCS基準・OSNAP非依存）
      (vla-StartUndoMark doc)
      (setq undo_started T)

      ;; 文字スタイルの固定高さを優先してオフセット・文字高さを算出
      (setq text-style-h (cdr (assoc 40 (tblsearch "STYLE" (getvar "TEXTSTYLE")))))
      (setq text-h (if (and text-style-h (> text-style-h 0.0)) text-style-h (getvar "TEXTSIZE")))
      (if (or (null text-h) (<= text-h 0.0)) (setq text-h 1.0))

      (setq i 1)
      (foreach p pts
        ;; 点の作成 (entmake POINT: UCS・OSNAPの影響を受けない)
        (entmake (list '(0 . "POINT") (cons 10 p)))

        ;; テキストの作成位置（点の右上へ文字高さ分オフセット）
        (setq text-p (list (+ (car p) text-h) (+ (cadr p) text-h) (if (caddr p) (caddr p) 0.0)))

        ;; テキストの作成 (ActiveX: 固定文字高さスタイルでも安定作図)
        (vla-addText target-space (strcat prefix (itoa i)) (vlax-3d-point text-p) text-h)

        (setq i (1+ i))
      )

      (vla-EndUndoMark doc)
      (setq undo_started nil)

      (princ (strcat "\n合計 " (itoa (length pts)) " 個の点を挿入しました。"))
    )
    (princ "\nLWポリラインが選択されませんでした。")
  )
  
  ;; 正常終了時のシステム変数復元
  (*error* nil)
  (princ)
)

(princ "\nコマンド「PLPT」がロードされました。")
(princ)