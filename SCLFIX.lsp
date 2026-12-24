;|
  SCLFIX.lsp - 面積・長さ基準スケーリングプログラム
  
  概要:
  選択した線分（長さ）または閉じたポリライン（面積）を基準とし、
  目標値に合わせて図形全体を一括スケーリングします。
  
  コマンド: SCLFIX
|;

(defun c:SCLFIX (/ ent-ref obj-ref obj-name-ref current-val target-val scale-factor 
                   scale-factor-func ss-all i ent-target obj-target center user-center
                   *error* undo_started)
  (vl-load-com)

  ;; ================================
  ;; エラーハンドラ（安全復元）
  ;; ================================
  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0) (command))
    (if undo_started (command "._UNDO" "_End"))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )
  
  ;; 1. 基準となる単一オブジェクトの選択
  (setq ent-ref nil)
  (while (null ent-ref)
    (setq ent-ref (car (entsel "\n面積または長さの基準となるオブジェクト（線または閉じたポリライン）を選択してください: ")))
    (if ent-ref
      (progn
        (setq obj-ref (vlax-ename->vla-object ent-ref))
        (setq obj-name-ref (vla-get-ObjectName obj-ref))
        
        (cond
          ;; 線分の場合
          ((= obj-name-ref "AcDbLine")
           (setq current-val (vla-get-Length obj-ref))
           (setq scale-factor-func (lambda (target curr) (/ target curr)))
           (setq center (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint obj-ref))))
           (princ (strcat "\n線分を選択: 現在の長さ = " (rtos current-val)))
          )
          
          ;; ポリラインの場合
          ((or (= obj-name-ref "AcDbPolyline") (= obj-name-ref "AcDb2dPolyline"))
           (if (= (vla-get-Closed obj-ref) :vlax-true)
             (progn
               (setq current-val (vla-get-Area obj-ref))
               (setq scale-factor-func (lambda (target curr) (sqrt (/ target curr))))
               (princ (strcat "\n閉じたポリラインを選択: 現在の面積 = " (rtos current-val)))
             )
             (progn
               (setq current-val (vla-get-Length obj-ref))
               (setq scale-factor-func (lambda (target curr) (/ target curr)))
               (princ (strcat "\n開いたポリラインを選択: 現在の長さ = " (rtos current-val)))
             )
           )
           (setq center (vlax-curve-getStartPoint ent-ref))
          )
          
          ;; それ以外
          (t
           (princ "\nエラー: 線またはポリラインを選択してください。")
           (setq ent-ref nil)
          )
        )
      )
    )
  )

  ;; 2. ターゲット数値の入力
  (setq target-val (getreal "\n目標とする数値（長さまたは面積）を入力してください: "))
  (while (or (null target-val) (<= target-val 0))
    (setq target-val (getreal "\n0より大きい有効な数値を入力してください: "))
  )

  ;; 3. 倍率の計算
  (setq scale-factor (scale-factor-func target-val current-val))
  (princ (strcat "\n計算された倍率: " (rtos scale-factor 2 8)))

  ;; 4. 変形対象オブジェクトの選択
  (princ "\n倍率を変更するすべてのオブジェクトを選択してください（基準オブジェクトも含めることができます）: ")
  (setq ss-all (ssget))
  
  (if ss-all
    (progn
      ;; 5. 基点の指定
      (setq user-center (getpoint "\n倍率変更の基点を指示 [デフォルトは基準オブジェクトの端点]: "))
      (if (null user-center) (setq user-center center))

      ;; 6. スケーリングの実行（UNDOグループ化）
      (command "._UNDO" "_Begin")
      (setq undo_started T)

      (setq i 0)
      (while (< i (sslength ss-all))
        (setq ent-target (ssname ss-all i))
        (setq obj-target (vlax-ename->vla-object ent-target))
        (vla-ScaleEntity obj-target (vlax-3d-point user-center) scale-factor)
        (setq i (1+ i))
      )

      (command "._UNDO" "_End")
      (setq undo_started nil)

      (princ (strcat "\n" (itoa (sslength ss-all)) " 個のオブジェクトを倍率 " (rtos scale-factor 2 8) " で処理しました。"))
    )
    (princ "\n対象オブジェクトが選択されなかったため、処理を中断しました。")
  )
  
  (*error* nil)
  (princ)
)

(princ "\nコマンド 'SCLFIX' がロードされました。")
(princ)