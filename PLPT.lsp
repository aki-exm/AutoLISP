;|
  PLPT.lsp - ポリライン頂点ラベル作成スクリプト
  
  概要:
  選択したポリラインの各頂点に点(POINT)を挿入し、
  その右上に「任意のプレフィックス + 頂点番号」のテキストを記述します。
|;

(defun c:PLPT (/ oldos oldecho ent prefix pts p text-p i text-h text-style-h *error* undo_started)
  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0) (command))
    (if undo_started (command "._UNDO" "_End"))
    (if oldos (setvar "OSMODE" oldos))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  ;; システム変数の保存
  (setq oldos (getvar "OSMODE"))
  (setq oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  
  ;; 1. ポリラインの選択
  (setq ent (car (entsel "\nポリラインを選択してください: ")))
  
  (if (and ent (= (cdr (assoc 0 (entget ent))) "LWPOLYLINE"))
    (progn
      ;; 2. 接頭辞の入力
      (setq prefix (getstring t "\n点名のプレフィックスを入力してください (例: No.): "))
      
      ;; 3. 頂点座標の抽出
      (setq pts '())
      (foreach x (entget ent)
        (if (= (car x) 10)
          (setq pts (cons (cdr x) pts))
        )
      )
      (setq pts (reverse pts)) ;; 頂点の順序を修正
      
      ;; 4. 点とテキストの作成
      (command "._UNDO" "_Begin")
      (setq undo_started T)

      (setvar "OSMODE" 0) ;; OSNAPをオフにして誤配置を防ぐ
      
      ;; テキストの高さ（現在のテキストサイズを取得）
      (setq text-h (getvar "TEXTSIZE"))
      ;; 文字スタイルの高さを取得（0.0なら可変高さ、0超なら固定高さ）
      (setq text-style-h (cdr (assoc 40 (tblsearch "STYLE" (getvar "TEXTSTYLE")))))

      (setq i 1)
      (foreach p pts
        ;; 点の作成 (POINT)
        (command "._POINT" p)
        
        ;; テキストの作成位置
        (setq text-p (list (+ (car p) text-h) (+ (cadr p) text-h) 0.0))
        
        ;; テキストの作成 (TEXT)
        (if (= text-style-h 0.0)
          (command "._TEXT" text-p text-h 0.0 (strcat prefix (itoa i)))
          (command "._TEXT" text-p 0.0 (strcat prefix (itoa i)))
        )
        
        (setq i (1+ i))
      )
      
      (command "._UNDO" "_End")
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