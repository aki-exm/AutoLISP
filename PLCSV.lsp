;|
  PLCSV.lsp - ポリライン頂点座標CSV出力スクリプト
  
  概要:
  選択したポリラインの頂点座標をCSVファイルに出力します。
  土木測量の慣習に合わせ、X列にCADのY座標、Y列にCADのX座標を出力します。
  3Dポリラインの場合は標高(Z座標)も正確に出力します。
|;

(defun c:PLCSV (/ ent data elev is-3d v-ent v-data v-pt pts pt csv-path file idx z-val oldecho *error*)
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
          ;; 3. 頂点座標の抽出（標高・OCS->WCS変換対応）
          (setq pts '())
          (if (= (cdr (assoc 0 data)) "LWPOLYLINE")
            ;; LWPOLYLINEの場合 (標高値38を考慮しOCS->WCS変換)
            (progn
              (setq elev (if (assoc 38 data) (cdr (assoc 38 data)) 0.0))
              (foreach item data
                (if (= (car item) 10)
                  (setq pts (cons (trans (list (cadr item) (caddr item) elev) ent 0) pts))
                )
              )
            )
            ;; OLD 2D POLYLINE / 3D POLYLINEの場合
            (progn
              (setq is-3d (= (logand (if (assoc 70 data) (cdr (assoc 70 data)) 0) 8) 8))
              (setq v-ent (entnext ent))
              (while (and v-ent (= (cdr (assoc 0 (setq v-data (entget v-ent)))) "VERTEX"))
                (if (= (logand (if (assoc 70 v-data) (cdr (assoc 70 v-data)) 0) 16) 0)
                  (progn
                    (setq v-pt (cdr (assoc 10 v-data)))
                    (if (not is-3d)
                      (setq v-pt (trans v-pt ent 0))
                    )
                    (setq pts (cons v-pt pts))
                  )
                )
                (setq v-ent (entnext v-ent))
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