;|
  PLCSV.lsp - ポリライン頂点座標CSV出力スクリプト
  
  概要:
  選択したポリラインの頂点座標をCSVファイルに出力します。
  土木測量の慣習に合わせ、X列にCADのY座標、Y列にCADのX座標を出力します。
  3Dポリラインの場合は標高(Z座標)も正確に出力します。
|;

(defun c:PLCSV (/ ent data pts pt csv-path file idx z-val oldecho *error*)
  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (if file (close file))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  
  ;; 1. ポリラインの選択
  (setq ent (car (entsel "\n頂点を出力するポリラインを選択: ")))
  
  (if (and ent
           (member (cdr (assoc 0 (setq data (entget ent)))) '("POLYLINE" "LWPOLYLINE")))
    (progn
      ;; 2. 保存ファイルの指定
      (setq csv-path (getfiled "CSVファイル保存" "" "csv" 1))
      
      (if csv-path
        (progn
          ;; 3. 頂点座標の抽出
          (setq pts '())
          (if (= (cdr (assoc 0 data)) "LWPOLYLINE")
            ;; LWPOLYLINEの場合 (2D)
            (foreach item data
              (if (= (car item) 10)
                (setq pts (cons (cdr item) pts))
              )
            )
            ;; OLD POLYLINE / 3D POLYLINEの場合
            (progn
              (setq ent (entnext ent))
              (while (and ent (= (cdr (assoc 0 (entget ent))) "VERTEX"))
                (setq pts (cons (cdr (assoc 10 (entget ent))) pts))
                (setq ent (entnext ent))
              )
            )
          )
          ;; 抽出した座標リストを反転（先頭から順に）
          (setq pts (reverse pts))
          
          ;; 4. CSVへの書き込み
          (setq file (open csv-path "w"))
          (if file
            (progn
              ;; ヘッダーを「点名,X,Y,Z」に出力
              (write-line "点名,X,Y,Z" file)
              (setq idx 1)
              (foreach pt pts
                ;; 土木測量の慣習に合わせ、X(縦)にCADのY、Y(横)にCADのXを出力
                ;; Z座標が存在する場合はその値を、なければ0.000を出力
                (setq z-val (if (caddr pt) (rtos (caddr pt) 2 3) "0.000"))
                (write-line 
                  (strcat 
                    (itoa idx) ","            ; 点名（頂点番号）
                    (rtos (cadr pt) 2 3) ","  ; X = CADのY座標（小数点以下3桁）
                    (rtos (car pt) 2 3)  ","  ; Y = CADのX座標（小数点以下3桁）
                    z-val                     ; Z = 標高または0.000
                  )
                  file
                )
                (setq idx (1+ idx))
              )
              (close file)
              (setq file nil)
              (princ (strcat "\n成功: " csv-path " に座標を出力しました。"))
            )
            (princ "\nエラー: ファイルを開けませんでした。")
          )
        )
        (princ "\nキャンセルされました。")
      )
    )
    (princ "\nエラー: ポリラインが選択されませんでした。")
  )
  
  (*error* nil)
  (princ)
)

(princ "\nコマンド PLCSV がロードされました。")
(princ)