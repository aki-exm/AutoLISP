;|
  PointZoom.lsp - ポリライン頂点順次確認スクリプト [メートル単位対応]
  
  概要:
  選択したポリラインの各頂点を順番に拡大表示（ズームアップ）します。
  土地造成開発工事などで、ポリラインが意図した点（交点など）から
  ズレていないかを確認するためのツールです。
  
  コマンド: PZ (Point Zoom)
  操作方法:
  - Enter / 空白: 次の頂点へ
  - B (Back): 前の頂点へ
  - X (Exit) / Esc: 終了
|;

;; デフォルトのズーム高さを保持するグローバル変数 (メートル単位: 3.0m)
(if (or (null *pz_default_height*) (<= *pz_default_height* 0.0) (> *pz_default_height* 50.0))
  (setq *pz_default_height* 3.0)
)

(defun c:PZ (/ ent data elev pz pts i len key p loop old-view zoom-h view-h mark-size p1 p2 p3 p4
               *error* oldecho view_saved)

  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0) (command))
    (if view_saved
      (progn
        ;; 一時保存ビューがあれば削除（ゴミを残さない）
        (command "._VIEW" "_Delete" "PZ_TEMP_PREV")
      )
    )
    (if oldecho (setvar "CMDECHO" oldecho))
    (redraw)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 1. ポリラインの選択
  (setq ent (car (entsel "\n確認するポリラインを選択してください: ")))
  
  (if (and ent (= (cdr (assoc 0 (setq data (entget ent)))) "LWPOLYLINE"))
    (progn
      ;; 現在のビューを保存（後で戻せるように）
      (command "._VIEW" "_Save" "PZ_TEMP_PREV")
      (setq view_saved T)

      ;; ズーム高さの確認（メートル単位: デフォルト3.0m）
      (initget 4) ; 負の値を禁止
      (setq zoom-h (getdist (strcat "\n頂点確認時の表示高さ [m] (Enterで前回値 <" (rtos *pz_default_height* 2 1) "> / 0で現在維持): ")))
      (cond
        ((null zoom-h) (setq zoom-h *pz_default_height*))
        ((= zoom-h 0.0) (setq zoom-h nil)) ; 0なら現在の高さを維持
        (t (setq *pz_default_height* zoom-h))
      )
      
      ;; 2. 頂点座標の抽出（OCS->現在UCSへ変換し傾いたUCS図面でも正確にズーム）
      (setq elev (if (assoc 38 data) (cdr (assoc 38 data)) 0.0))
      (setq pts '())
      (foreach x data
        (if (= (car x) 10)
          (setq pts (cons (trans (list (cadr x) (caddr x) elev) ent 1) pts))
        )
      )
      (setq pts (reverse pts))
      (setq len (length pts))
      
      ;; 3. 順次ズームループ
      (setq i 0)
      (setq loop t)
      
      (princ "\n--- 頂点確認開始 (Enter:次へ, B:前へ, X:終了) ---")
      
      (while (and loop (< i len) (>= i 0))
        (setq p (nth i pts))
        
        ;; 頂点へズーム（中心に配置）
        (if zoom-h
          (command "._ZOOM" "_C" p zoom-h)
          (command "._ZOOM" "_C" p "")
        )
        
        ;; 視覚的ガイド：現在の画面高さに連動した十字マークを表示
        (setq view-h (getvar "VIEWSIZE"))
        (setq mark-size (* view-h 0.04)) ; 画面高さの4%サイズ
        (setq pz (if (caddr p) (caddr p) 0.0))
        (setq p1 (list (- (car p) mark-size) (cadr p) pz))
        (setq p2 (list (+ (car p) mark-size) (cadr p) pz))
        (setq p3 (list (car p) (- (cadr p) mark-size) pz))
        (setq p4 (list (car p) (+ (cadr p) mark-size) pz))
        (grdraw p1 p2 1 1) ;; 赤い水平十字線
        (grdraw p3 p4 1 1) ;; 赤い垂直十字線
        
        (setq key (strcase (getstring (strcat "\n[" (itoa (1+ i)) "/" (itoa len) "] 次へ[Enter], 戻る[B], 終了[X]: "))))
        
        (redraw) ;; 目印を消去して更新

        (cond
          ((= key "B") (setq i (1- i))) ;; 前へ
          ((= key "X") (setq loop nil))  ;; 終了
          (t (setq i (1+ i)))            ;; 次へ（Enter含む）
        )
        
        ;; 範囲外チェック
        (if (< i 0) 
          (progn (princ "\n最初の頂点です。") (setq i 0))
        )
        (if (>= i len)
          (progn (princ "\n最後の頂点まで確認しました。") (setq loop nil))
        )
      )
      
      ;; 4. 終了処理
      (initget "Yes No")
      (setq key (getkword "\n元の表示範囲に戻りますか？ [Yes/No] <Yes>: "))
      (if (or (= key "Yes") (= key nil))
        (command "._VIEW" "_Restore" "PZ_TEMP_PREV")
      )
      (command "._VIEW" "_Delete" "PZ_TEMP_PREV")
      (setq view_saved nil)
      
      (princ "\n確認を終了しました。")
    )
    (princ "\nLWポリラインが選択されませんでした。")
  )
  
  (*error* nil)
  (princ)
)

(princ "\nコマンド「PZ」[メートル単位対応] がロードされました（ポリライン頂点ズーム）。")
(princ)