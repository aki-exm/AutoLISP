;|
  SCLFIX.lsp - 面積・長さ基準スケーリングプログラム
  
  概要:
  選択した線分（長さ）または閉じたポリライン（面積）を基準とし、
  目標値に合わせて図形全体を一括スケーリングします。
  
  コマンド: SCLFIX
|;

(defun sclfix:select-ref (/ ent-ref obj-ref obj-name-ref current-val scale-factor-func center sel-done)
  (setq sel-done nil)
  (while (not sel-done)
    (setvar "ERRNO" 0)
    (setq ent-ref (car (entsel "\n面積または長さの基準となるオブジェクト（線またはポリライン）を選択してください: ")))
    (cond
      ((null ent-ref)
       (if (= (getvar "ERRNO") 52)
         (setq sel-done T)
         (princ "\nオブジェクトが選択されませんでした。再度クリックしてください（Enterで終了）。")
       )
      )
      (t
       (setq obj-ref (vlax-ename->vla-object ent-ref)
             obj-name-ref (vla-get-ObjectName obj-ref)
             current-val nil)
       (cond
         ((= obj-name-ref "AcDbLine")
          (setq current-val (vla-get-Length obj-ref)
                scale-factor-func (lambda (target curr) (/ target curr))
                center (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint obj-ref))))
          (princ (strcat "\n線分を選択: 現在の長さ = " (rtos current-val)))
         )
         ((or (= obj-name-ref "AcDbPolyline") (= obj-name-ref "AcDb2dPolyline"))
          (if (= (vla-get-Closed obj-ref) :vlax-true)
            (progn
              (setq current-val (vla-get-Area obj-ref)
                    scale-factor-func (lambda (target curr) (sqrt (/ target curr))))
              (princ (strcat "\n閉じたポリラインを選択: 現在の面積 = " (rtos current-val)))
            )
            (progn
              (setq current-val (vla-get-Length obj-ref)
                    scale-factor-func (lambda (target curr) (/ target curr)))
              (princ (strcat "\n開いたポリラインを選択: 現在の長さ = " (rtos current-val)))
            )
          )
          (setq center (vlax-curve-getStartPoint ent-ref))
         )
         (t
          (princ "\nエラー: 線またはポリラインを選択してください。")
          (setq ent-ref nil)
         )
       )
       (if ent-ref
         (if (or (null current-val) (<= current-val 0.0))
           (progn
             (princ "\nエラー: 選択された図形の長さまたは面積が 0 のため基準にできません。")
             (setq ent-ref nil)
           )
           (setq sel-done T)
         )
       )
      )
    )
  )
  (if ent-ref (list current-val scale-factor-func center) nil)
)

(defun c:SCLFIX (/ doc ref-info current-val scale-factor-func center target-val scale-factor
                   ss-all i obj-target user-center scale-res ok-cnt skip-cnt *error* undo_started)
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
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中止"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))

  ;; 1. 基準オブジェクト選択 -> 2. 目標値入力 -> 3. 対象選択
  (setq ref-info (sclfix:select-ref))
  (cond
    ((not ref-info)
     (princ "\nキャンセルされました。")
    )
    ((progn
       (setq current-val (nth 0 ref-info)
             scale-factor-func (nth 1 ref-info)
             center (nth 2 ref-info))
       (initget 6)
       (null (setq target-val (getreal "\n目標とする数値（長さまたは面積）を入力してください: ")))
     )
     (princ "\nキャンセルされました。")
    )
    ((progn
       (setq scale-factor (scale-factor-func target-val current-val))
       (princ (strcat "\n計算された倍率: " (rtos scale-factor 2 8)))
       (princ "\n倍率を変更するすべてのオブジェクトを選択してください（基準オブジェクトも含めることができます）: ")
       (null (setq ss-all (ssget)))
     )
     (princ "\n対象オブジェクトが選択されなかったため、処理を中断しました。")
    )
    (t
     ;; 5. 基点の指定（UCSクリック時はWCSへ変換）
     (setq user-center (getpoint "\n倍率変更の基点を指示 [Enterで基準オブジェクトの端点]: "))
     (if (null user-center)
       (setq user-center center)
       (setq user-center (trans user-center 1 0))
     )

     ;; 6. スケーリングの実行（ActiveX UNDOグループ化＋ロック画層保護）
     (vla-StartUndoMark doc)
     (setq undo_started T)

     (setq i 0 ok-cnt 0 skip-cnt 0)
     (while (< i (sslength ss-all))
       (setq obj-target (vlax-ename->vla-object (ssname ss-all i)))
       (setq scale-res (vl-catch-all-apply 'vla-ScaleEntity (list obj-target (vlax-3d-point user-center) scale-factor)))
       (if (vl-catch-all-error-p scale-res)
         (setq skip-cnt (1+ skip-cnt))
         (setq ok-cnt (1+ ok-cnt))
       )
       (setq i (1+ i))
     )

     (vla-EndUndoMark doc)
     (setq undo_started nil)

     (princ (strcat "\n" (itoa ok-cnt) " 個のオブジェクトを倍率 " (rtos scale-factor 2 8) " で処理しました。"))
     (if (> skip-cnt 0)
       (princ (strcat "\n注意: ロック画層等により " (itoa skip-cnt) " 個のオブジェクトはスキップしました。"))
     )
    )
  )
  
  (*error* nil)
  (princ)
)

(princ "\nコマンド 'SCLFIX' がロードされました。")
(princ)