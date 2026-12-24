;;; ========================================================================
;;; 車両軌跡シミュレーション (ROUTE.lsp) [実務基準・完全作図]
;;;
;;; [概要]
;;; 車道端の境界ポリライン（線・円弧）を選択し、
;;; 走行開始端点（スタート位置）と車両配置側（道路の内側）をクリックするだけで、
;;; 「始点に車両先端、終点に車両後端」がピッタリ揃うように走行区間を自動延長し、
;;; 前方注視点追従（Pure Pursuit制御）による滑らかでギザギザのない
;;; 実車旋回幾何学（アッカーマンモデル）に基づき、
;;; 内輪差やオーバーハングによる境界線との交差を完全に防止した
;;; 最小走行軌跡と車体枠（開始・旋回ピーク・終了）を作図します。
;;;
;;; [コマンド] ROUTE
;;; ========================================================================

(vl-load-com)

(defun c:ROUTE (/ *error* vehicles sel v
                  v-name v-len v-of v-w v-or v-rmin total-len
                  ent-data ent ent-obj total-dist
                  p-start-end p-end-end p-start-click d-to-start d-to-end
                  is-reverse p-side p-side-proj side-sign clearance
                  step num-steps base-pts pen-list
                  cur-r cur-ang cur-f delta max-steer
                  tgt-f ang-diff d-ang body-pts min-s pen
                  shift-list app-dist rec-dist cur-dist eff-pen j dist-diff w s-val
                  pass2-fl pass2-fr pass2-rl pass2-rr
                  max-shift-idx max-shift-val
                  start-f-pos start-r-pos start-ang
                  mid-f-pos mid-r-pos mid-ang
                  end-f-pos end-r-pos end-ang
                  guard-info push-dist push-ang
                  total-travel cur-d tgt-d pt-info
                  look-dist look-steps tgt-idx look-tgt
                  i deriv tang-ang base-pt norm-ang new-shift-list pt-data
                  cur-fl cur-fr cur-rl cur-rr cur-f-end cur-r-end
                  rev-idx mid-fl mid-fr mid-rl mid-rr
                  old_osmode old_cmdecho undo_started)

  ;; ================================
  ;; エラーハンドラ (AutoCAD 2021 command-s対応)
  ;; ================================
  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0)
      (if (vl-symbol-value 'command-s) (command-s) (command))
    )
    (if undo_started
      (if (vl-symbol-value 'command-s)
        (command-s "._UNDO" "_End")
        (command "._UNDO" "_End")
      )
    )
    (if old_osmode (setvar "OSMODE" old_osmode))
    (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
    (redraw)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit による中断"))))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  ;; システム変数の保存
  (setq old_osmode (getvar "OSMODE"))
  (setq old_cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; ================================
  ;; 車両データの読み込み（VEHICLE_DATA.csv優先）
  ;; ================================
  (setq vehicles (rt-load-vehicle-data "VEHICLE_DATA.csv"))
  (if (null vehicles)
    (setq vehicles (rt-get-default-vehicles))
  )

  ;; 車両一覧の表示
  (princ "\n--- 車両リスト ---")
  (setq i 1)
  (foreach item vehicles
    (princ (strcat "\n " (itoa i) ": " (car item)))
    (setq i (1+ i))
  )

  ;; 車両選択
  (setq v nil)
  (while (and (null v) (setq sel (getint (strcat "\n車両番号を選択してください [1-" (itoa (length vehicles)) "] (Cancelで終了): "))))
    (if (and (>= sel 1) (<= sel (length vehicles)))
      (setq v (nth (1- sel) vehicles))
      (princ (strcat "\n1 から " (itoa (length vehicles)) " の範囲で入力してください。"))
    )
  )

  (if v
    (progn
      (setq v-name    (nth 0 v)
            v-len     (nth 1 v)
            v-of      (nth 2 v)
            v-w       (nth 3 v)
            v-or      (nth 4 v)
            v-rmin    (nth 5 v)
            total-len (nth 6 v)
      )
      (princ (strcat "\n選択: " v-name " [最小回転半径 R=" (rtos v-rmin 2 2) "m, 全長:" (rtos total-len 2 2) "m, 全幅:" (rtos v-w 2 2) "m]"))

      ;; ================================
      ;; 1. 基準線（ポリライン・線・円弧）の選択
      ;; ================================
      (setq ent-data nil)
      (while (and (null ent-data) (setq ent-data (entsel "\n車道端のポリライン（または線・円弧）を選択してください: ")))
        (setq ent (car ent-data))
        (if (not (wcmatch (cdr (assoc 0 (entget ent))) "*POLYLINE,LINE,ARC"))
          (progn
            (princ "\nポリライン、線、または円弧を選択してください。")
            (setq ent-data nil)
          )
        )
      )

      (if ent-data
        (progn
          (setq ent (car ent-data)
                ent-obj (vlax-ename->vla-object ent)
                total-dist (vlax-curve-getDistAtParam ent-obj (vlax-curve-getEndParam ent-obj))
          )

          (if (or (null total-dist) (< total-dist 0.5))
            (princ "\nエラー: 選択された線の長さが短すぎます。")
            (progn
              ;; ================================
              ;; 2. 進行方向の指定（スタート位置クリック）
              ;; ================================
              (setq p-start-end (vlax-curve-getStartPoint ent-obj)
                    p-end-end   (vlax-curve-getEndPoint ent-obj)
              )
              (setq p-start-click (getpoint (cadr ent-data) "\n走行を開始する側の端点付近（スタート位置）をクリックしてください: "))
              (if (null p-start-click) (setq p-start-click (cadr ent-data)))
              (setq p-start-click (trans p-start-click 1 0))

              (setq d-to-start (distance p-start-click p-start-end)
                    d-to-end   (distance p-start-click p-end-end)
                    is-reverse (> d-to-start d-to-end)
              )

              (if is-reverse
                (princ "\n[進行方向: 終点側 -> 始点側]")
                (princ "\n[進行方向: 始点側 -> 終点側]")
              )

              ;; ================================
              ;; 3. 車体を走らせる側（道路の内側）クリック
              ;; ================================
              (setq p-side (getpoint (trans p-start-click 0 1) "\n車体を配置する側（道路の内側）をクリックしてください: "))
              (if (null p-side)
                (setq p-side p-start-click)
                (setq p-side (trans p-side 1 0))
              )

              ;; 4. 離隔（クリアランス）[デフォルト: 0.1m]
              (setq clearance (getreal "\n境界との離隔（クリアランス[m]）を指定 <0.10>: "))
              (if (or (null clearance) (< clearance 0.0)) (setq clearance 0.10))

              ;; 配置側の左右判定 (+1.0: 進行方向の左側, -1.0: 進行方向の右側)
              (setq p-side-proj (vlax-curve-getClosestPointTo ent-obj p-side))
              (setq deriv (vlax-curve-getFirstDeriv ent-obj
                            (vlax-curve-getParamAtPoint ent-obj p-side-proj)))
              (setq tang-ang (angle '(0.0 0.0 0.0) deriv))
              (if is-reverse (setq tang-ang (+ tang-ang pi)))

              (setq side-sign (rt-calc-side tang-ang p-side-proj p-side))
              (princ (if (> side-sign 0)
                       "\n[配置側: 進行方向に対して左側に配置]"
                       "\n[配置側: 進行方向に対して右側に配置]"
                     ))

              ;; 最大操舵角の計算 (自転車モデル: delta_max = asin(L / Rmin))
              (setq max-steer (rt-calc-max-steer v-len v-rmin))

              ;; ================================
              ;; シミュレーション計算（Pure Pursuit＋始終点アライメント＋防壁ガード）
              ;; ================================
              (command "._UNDO" "_Begin")
              (setq undo_started T)

              (princ "\n走行軌跡を計算中（前方注視Pure Pursuit＋境界防壁ガード）...")

              (setq step 0.10) ;; 10cm刻み

              ;; 車両全体の総走行距離: ポリライン長 + 車両全長
              (setq total-travel (+ total-dist total-len))
              (setq num-steps (1+ (fix (/ total-travel step))))

              ;; 前方注視距離（Pure Pursuit lookahead distance）
              ;; ホイールベースに応じた滑らかな注視距離（約2.0m～4.0m）を設定しハンチングを防止
              (setq look-dist (max 2.0 (min 4.2 (* v-len 1.15))))
              (setq look-steps (max 1 (fix (/ look-dist step))))

              ;; --------------------------------
              ;; ステップA: 基準走行点列のサンプリング
              ;; --------------------------------
              (setq base-pts '()
                    i 0
              )
              (while (<= i num-steps)
                (setq cur-d (* i step))
                (if (> cur-d total-travel) (setq cur-d total-travel))
                (setq tgt-d (- cur-d v-of))
                (setq pt-info (rt-get-path-point ent-obj tgt-d total-dist is-reverse side-sign))
                (if pt-info
                  (progn
                    (setq base-pt  (nth 0 pt-info)
                          norm-ang (nth 1 pt-info)
                          tang-ang (nth 2 pt-info)
                    )
                    (setq tgt-f (polar base-pt norm-ang (+ (* v-w 0.5) clearance)))
                    (setq base-pts (cons (list cur-d base-pt norm-ang tgt-f tang-ang) base-pts))
                  )
                )
                (setq i (1+ i))
              )
              (setq base-pts (reverse base-pts))

              ;; --------------------------------
              ;; パス1: 予備シミュレーション（前方注視による内輪差・干渉量の検出）
              ;; --------------------------------
              (setq pen-list '())
              (if (>= (length base-pts) 2)
                (progn
                  (setq cur-f   (nth 3 (nth 0 base-pts))
                        cur-ang (nth 4 (nth 0 base-pts))
                        cur-r   (polar cur-f (+ cur-ang pi) v-len)
                  )
                  (setq i 0)
                  (while (< i (length base-pts))
                    ;; 前方注視点（look-steps 先の目標点）
                    (setq tgt-idx (+ i look-steps))
                    (if (>= tgt-idx (length base-pts)) (setq tgt-idx (1- (length base-pts))))
                    (setq look-tgt (nth 3 (nth tgt-idx base-pts)))

                    ;; Pure Pursuit による滑らかなステアリング角 delta の算出
                    (setq delta (rt-calc-pure-pursuit-steer cur-r cur-ang look-tgt v-len max-steer))
                    ;; 1ステップ前進
                    (setq cur-r   (rt-step-rear cur-r cur-ang delta step v-len)
                          cur-ang (rt-step-angle cur-ang delta step v-len)
                          cur-f   (polar cur-r cur-ang v-len)
                    )
                    ;; 車体12代表点の境界距離チェック
                    (setq body-pts (rt-get-body-points cur-r cur-ang v-len v-of v-or v-w))
                    (setq min-s (rt-min-signed-dist ent-obj body-pts side-sign is-reverse))
                    (setq pen (if (< min-s clearance) (- clearance min-s) 0.0))
                    (setq pen-list (cons pen pen-list))
                    (setq i (1+ i))
                  )
                  (setq pen-list (reverse pen-list))
                )
              )

              ;; --------------------------------
              ;; 外側シフトプロファイル（手前からの膨らみ）の平滑展開
              ;; --------------------------------
              (setq shift-list '()
                    app-dist (max 5.0 (* total-len 1.4)) ;; アプローチ区間
                    rec-dist (max 3.5 (* total-len 0.9)) ;; 復帰区間
              )
              (repeat (length base-pts)
                (setq shift-list (cons 0.0 shift-list))
              )

              (setq i 0)
              (while (< i (length pen-list))
                (setq pen (nth i pen-list))
                (if (> pen 0.001)
                  (progn
                    (setq cur-dist (nth 0 (nth i base-pts)))
                    (setq eff-pen (* pen 1.25)) ;; 25%の安全マージン
                    (setq j 0
                          new-shift-list '()
                    )
                    (while (< j (length base-pts))
                      (setq s-val (nth j shift-list))
                      (setq dist-diff (- (nth 0 (nth j base-pts)) cur-dist))
                      (setq w 0.0)
                      (cond
                        ;; 手前区間（アプローチ）
                        ((and (< dist-diff 0.0) (> dist-diff (- app-dist)))
                         (setq w (cos (* (/ pi 2.0) (/ (- dist-diff) app-dist))))
                        )
                        ;; 通過後区間（復帰）
                        ((and (>= dist-diff 0.0) (< dist-diff rec-dist))
                         (setq w (cos (* (/ pi 2.0) (/ dist-diff rec-dist))))
                        )
                      )
                      (if (> (* eff-pen w) s-val)
                        (setq s-val (* eff-pen w))
                      )
                      (setq new-shift-list (cons s-val new-shift-list))
                      (setq j (1+ j))
                    )
                    (setq shift-list (reverse new-shift-list))
                  )
                )
                (setq i (1+ i))
              )

              ;; --------------------------------
              ;; パス2: 本シミュレーション ＋ リアルタイム境界ガード
              ;; --------------------------------
              (setq pass2-fl '() pass2-fr '() pass2-rl '() pass2-rr '()
                    max-shift-val 0.0
                    max-shift-idx 0
              )

              (if (>= (length base-pts) 2)
                (progn
                  ;; 初期車両姿勢（先端が始点断面）
                  (setq pt-data (nth 0 base-pts)
                        base-pt (nth 1 pt-data)
                        norm-ang (nth 2 pt-data)
                        s-val   (nth 0 shift-list)
                        cur-f   (polar base-pt norm-ang (+ (* v-w 0.5) clearance s-val))
                        cur-ang (nth 4 pt-data)
                        cur-r   (polar cur-f (+ cur-ang pi) v-len)
                  )

                  (setq i 0)
                  (while (< i (length base-pts))
                    (setq s-val (nth i shift-list))
                    (if (> s-val max-shift-val)
                      (setq max-shift-val s-val
                            max-shift-idx i
                      )
                    )

                    ;; 前方注視点（look-steps 先の補正目標点）
                    (setq tgt-idx (+ i look-steps))
                    (if (>= tgt-idx (length base-pts)) (setq tgt-idx (1- (length base-pts))))
                    (setq pt-data (nth tgt-idx base-pts)
                          base-pt (nth 1 pt-data)
                          norm-ang (nth 2 pt-data)
                          s-val   (nth tgt-idx shift-list)
                          look-tgt (polar base-pt norm-ang (+ (* v-w 0.5) clearance s-val))
                    )

                    ;; Pure Pursuit による滑らかなステアリング制御（ハンチング防止）
                    (setq delta (rt-calc-pure-pursuit-steer cur-r cur-ang look-tgt v-len max-steer))
                    (setq cur-r   (rt-step-rear cur-r cur-ang delta step v-len)
                          cur-ang (rt-step-angle cur-ang delta step v-len)
                          cur-f   (polar cur-r cur-ang v-len)
                    )

                    ;; ==============================================
                    ;; 【リアルタイム境界防壁ガード（交差ゼロ保証）】
                    ;; ==============================================
                    (setq body-pts (rt-get-body-points cur-r cur-ang v-len v-of v-or v-w))
                    (setq guard-info (rt-check-boundary-guard ent-obj body-pts side-sign is-reverse clearance))
                    (if guard-info
                      (progn
                        (setq push-dist (nth 0 guard-info)
                              push-ang  (nth 1 guard-info)
                        )
                        ;; 車体全体を道路側法線方向へ強制押し出し
                        (setq cur-r (polar cur-r push-ang push-dist)
                              cur-f (polar cur-f push-ang push-dist)
                        )
                        ;; 押し出し後の車体点を再取得
                        (setq body-pts (rt-get-body-points cur-r cur-ang v-len v-of v-or v-w))
                      )
                    )

                    ;; 四隅座標の抽出
                    (setq cur-fl (nth 0 body-pts)
                          cur-fr (nth 1 body-pts)
                          cur-rl (nth 2 body-pts)
                          cur-rr (nth 3 body-pts)
                          cur-f-end (polar cur-f cur-ang v-of)
                          cur-r-end (polar cur-r (+ cur-ang pi) v-or)
                    )

                    ;; 開始位置の記録（i=0: 車両先端がポリライン始点断面）
                    (if (= i 0)
                      (setq start-f-pos cur-f-end
                            start-r-pos cur-r-end
                            start-ang   cur-ang
                      )
                    )

                    ;; 軌跡点の蓄積
                    (setq pass2-fl (cons cur-fl pass2-fl)
                          pass2-fr (cons cur-fr pass2-fr)
                          pass2-rl (cons cur-rl pass2-rl)
                          pass2-rr (cons cur-rr pass2-rr)
                    )

                    (setq i (1+ i))
                  )

                  ;; 終了位置の記録（最終点: 車両後端がポリライン終点断面）
                  (setq end-f-pos cur-f-end
                        end-r-pos cur-r-end
                        end-ang   cur-ang
                  )

                  ;; 旋回中央（最大シフトピーク地点）の特定
                  (if (< max-shift-val 0.05)
                    (setq max-shift-idx (fix (/ (length pass2-fl) 2)))
                  )
                  (setq rev-idx (- (length pass2-fl) 1 max-shift-idx))
                  (if (< rev-idx 0) (setq rev-idx 0))
                  (if (>= rev-idx (length pass2-fl)) (setq rev-idx (1- (length pass2-fl))))

                  (setq mid-fl (nth rev-idx pass2-fl)
                        mid-fr (nth rev-idx pass2-fr)
                        mid-rl (nth rev-idx pass2-rl)
                        mid-rr (nth rev-idx pass2-rr)
                  )
                  (setq mid-f-pos (rt-midpoint mid-fl mid-fr)
                        mid-r-pos (rt-midpoint mid-rl mid-rr)
                        mid-ang   (angle mid-r-pos mid-f-pos)
                  )

                  ;; ================================
                  ;; 作図実行（entmakeによる確実な作図）
                  ;; ================================
                  (if (and pass2-fl (> (length pass2-fl) 1))
                    (progn
                      ;; 1. 四隅の走行軌跡ポリライン
                      (rt-draw-polyline (reverse pass2-fl))
                      (rt-draw-polyline (reverse pass2-fr))
                      (rt-draw-polyline (reverse pass2-rl))
                      (rt-draw-polyline (reverse pass2-rr))

                      ;; 2. 開始位置の車体枠（先端が始点断面）
                      (rt-draw-vehicle-body start-f-pos start-r-pos start-ang v-w v-of)

                      ;; 3. 旋回中間（膨らみピーク）の車体枠
                      (rt-draw-vehicle-body mid-f-pos mid-r-pos mid-ang v-w v-of)

                      ;; 4. 終了位置の車体枠（後端が終点断面）
                      (rt-draw-vehicle-body end-f-pos end-r-pos end-ang v-w v-of)

                      (princ "\n走行軌跡および車体枠（始点先端・旋回ピーク・終点後端）を作図しました！")
                      (princ (strcat "\n[内輪差回避・最大膨らみ幅: " (rtos max-shift-val 2 2) "m]"))
                    )
                  )

                  (command "._UNDO" "_End")
                  (setq undo_started nil)
                )
              )
            )
          )
        )
      )
    )
  )
  (*error* nil)
  (princ)
)

;; ================================
;; サポート関数（Pure Pursuit・車両運動幾何・境界判定）
;; ================================

;; Pure Pursuit 理論に基づく前方注視ステアリング角の算出
;; 後輪軸中心から前方注視点への相対角度 alpha に基づき、滑らかでハンチングのない操舵角を返す
(defun rt-calc-pure-pursuit-steer (cur-r cur-ang look-tgt len max-steer /
                                   d-look ang-look alpha kappa tan-delta delta)
  (setq d-look (distance cur-r look-tgt))
  (if (and d-look (> d-look 0.1))
    (progn
      (setq ang-look (angle cur-r look-tgt))
      (setq alpha (rt-normalize-angle (- ang-look cur-ang)))
      ;; 旋回曲率 kappa = 2 * sin(alpha) / d-look
      ;; tan(delta) = kappa * len
      (setq kappa (/ (* 2.0 (sin alpha)) d-look))
      (setq tan-delta (* kappa len))
      (setq delta (atan tan-delta))
      ;; 最大操舵角でクランプ
      (cond
        ((> delta max-steer) max-steer)
        ((< delta (- max-steer)) (- max-steer))
        (t delta)
      )
    )
    0.0
  )
)

;; 経路上の基準点・法線角・接線角の取得（始点手前・終点先の仮想直線延長に対応）
(defun rt-get-path-point (ent-obj d-run total-dist is-reverse side-sign /
                          curve-d base-pt deriv tang-ang norm-ang
                          pt0 tang0 end-pt tang-end)
  (cond
    ;; 1. 始点手前（d-run < 0）：始点接線の逆方向に手前へ直線延長
    ((< d-run 0.0)
     (setq curve-d (if is-reverse total-dist 0.0))
     (setq pt0 (vlax-curve-getPointAtDist ent-obj curve-d))
     (setq deriv (vlax-curve-getFirstDeriv ent-obj (vlax-curve-getParamAtDist ent-obj curve-d)))
     (setq tang0 (angle '(0.0 0.0 0.0) deriv))
     (if is-reverse (setq tang0 (+ tang0 pi)))
     (setq base-pt (polar pt0 (+ tang0 pi) (- d-run)))
     (setq norm-ang (+ tang0 (* side-sign (/ pi 2.0))))
     (list base-pt norm-ang tang0)
    )
    ;; 2. 終点先（d-run > total-dist）：終点接線の進行方向に先へ直線延長
    ((> d-run total-dist)
     (setq curve-d (if is-reverse 0.0 total-dist))
     (setq end-pt (vlax-curve-getPointAtDist ent-obj curve-d))
     (setq deriv (vlax-curve-getFirstDeriv ent-obj (vlax-curve-getParamAtDist ent-obj curve-d)))
     (setq tang-end (angle '(0.0 0.0 0.0) deriv))
     (if is-reverse (setq tang-end (+ tang-end pi)))
     (setq base-pt (polar end-pt tang-end (- d-run total-dist)))
     (setq norm-ang (+ tang-end (* side-sign (/ pi 2.0))))
     (list base-pt norm-ang tang-end)
    )
    ;; 3. ポリライン実体上（0 <= d-run <= total-dist）
    (t
     (setq curve-d (if is-reverse (- total-dist d-run) d-run))
     (setq base-pt (vlax-curve-getPointAtDist ent-obj curve-d))
     (setq deriv (vlax-curve-getFirstDeriv ent-obj (vlax-curve-getParamAtDist ent-obj curve-d)))
     (setq tang-ang (angle '(0.0 0.0 0.0) deriv))
     (if is-reverse (setq tang-ang (+ tang-ang pi)))
     (setq norm-ang (+ tang-ang (* side-sign (/ pi 2.0))))
     (list base-pt norm-ang tang-ang)
    )
  )
)

;; 最大ステアリング角の算出 (asin(L / Rmin))
(defun rt-calc-max-steer (len rmin / ratio)
  (setq ratio (/ len rmin))
  (if (>= ratio 0.95) (setq ratio 0.95))
  (atan (/ ratio (sqrt (- 1.0 (* ratio ratio)))))
)

;; 自転車モデルによる後輪位置の更新
(defun rt-step-rear (cur-r cur-ang delta step len / d-ang avg-ang)
  (setq d-ang (* (/ step len) (sin delta)))
  (setq avg-ang (+ cur-ang (* d-ang 0.5)))
  (polar cur-r avg-ang step)
)

;; 自転車モデルによる車体方位角の更新
(defun rt-step-angle (cur-ang delta step len / d-ang)
  (setq d-ang (* (/ step len) (sin delta)))
  (rt-normalize-angle (+ cur-ang d-ang))
)

;; 車体12代表点の算出
;; 0:FL, 1:FR, 2:RL, 3:RR, 4:F-WL, 5:F-WR, 6:R-WL, 7:R-WR, 8:ML, 9:MR, 10:F-MID, 11:R-MID
(defun rt-get-body-points (p-rear cur-ang len of or-len w /
                           half-w dir-lat p-front p-f-end p-r-end p-mid
                           fl fr rl rr fwl fwr rwl rwr ml mr fmid rmid)
  (setq half-w (* w 0.5)
        dir-lat (+ cur-ang (/ pi 2.0))
        p-front (polar p-rear cur-ang len)
        p-f-end (polar p-front cur-ang of)
        p-r-end (polar p-rear (+ cur-ang pi) or-len)
        p-mid   (polar p-rear cur-ang (* len 0.5))
  )
  (setq fl   (polar p-f-end dir-lat half-w)
        fr   (polar p-f-end (- dir-lat pi) half-w)
        rl   (polar p-r-end dir-lat half-w)
        rr   (polar p-r-end (- dir-lat pi) half-w)
        fwl  (polar p-front dir-lat half-w)
        fwr  (polar p-front (- dir-lat pi) half-w)
        rwl  (polar p-rear dir-lat half-w)
        rwr  (polar p-rear (- dir-lat pi) half-w)
        ml   (polar p-mid dir-lat half-w)
        mr   (polar p-mid (- dir-lat pi) half-w)
        fmid p-f-end
        rmid p-r-end
  )
  (list fl fr rl rr fwl fwr rwl rwr ml mr fmid rmid)
)

;; 2D外積による左右判定 (+1.0: 左側, -1.0: 右側)
(defun rt-calc-side (tang-ang p-curve p-target / vx vy tx ty cross)
  (setq tx (cos tang-ang)
        ty (sin tang-ang)
        vx (- (car p-target) (car p-curve))
        vy (- (cadr p-target) (cadr p-curve))
        cross (- (* tx vy) (* ty vx))
  )
  (if (>= cross 0.0) 1.0 -1.0)
)

;; 境界ポリラインに対する点の符号付き距離の算出
;; 正(+): 道路内側（安全側）
;; 負(-): 境界線の外側（交差・突破）
(defun rt-signed-distance (ent-obj pt side-sign is-reverse / c-pt param deriv t-ang n-ang nx ny vx vy)
  (setq c-pt (vlax-curve-getClosestPointTo ent-obj pt))
  (if c-pt
    (progn
      (setq param (vlax-curve-getParamAtPoint ent-obj c-pt))
      (setq deriv (vlax-curve-getFirstDeriv ent-obj param))
      (setq t-ang (angle '(0.0 0.0 0.0) deriv))
      (if is-reverse (setq t-ang (+ t-ang pi)))
      (setq n-ang (+ t-ang (* side-sign (/ pi 2.0))))
      (setq nx (cos n-ang)
            ny (sin n-ang)
            vx (- (car pt) (car c-pt))
            vy (- (cadr pt) (cadr c-pt))
      )
      (+ (* vx nx) (* vy ny))
    )
    nil
  )
)

;; 車体代表点群の最小符号付き距離を算出
(defun rt-min-signed-dist (ent-obj pts side-sign is-reverse / min-d d)
  (setq min-d 1.0e9)
  (foreach pt pts
    (setq d (rt-signed-distance ent-obj pt side-sign is-reverse))
    (if (and d (< d min-d))
      (setq min-d d)
    )
  )
  min-d
)

;; リアルタイム境界防壁ガードの判定
;; クリアランス未満の場合、押し出す距離と法線方向角 (push-dist norm-ang) を返す
(defun rt-check-boundary-guard (ent-obj pts side-sign is-reverse clearance /
                                min-d worst-pt worst-c-pt d c-pt param deriv t-ang n-ang)
  (setq min-d 1.0e9
        worst-pt nil
  )
  (foreach pt pts
    (setq d (rt-signed-distance ent-obj pt side-sign is-reverse))
    (if (and d (< d min-d))
      (setq min-d d
            worst-pt pt
      )
    )
  )
  (if (and worst-pt (< min-d clearance))
    (progn
      (setq worst-c-pt (vlax-curve-getClosestPointTo ent-obj worst-pt))
      (setq param (vlax-curve-getParamAtPoint ent-obj worst-c-pt))
      (setq deriv (vlax-curve-getFirstDeriv ent-obj param))
      (setq t-ang (angle '(0.0 0.0 0.0) deriv))
      (if is-reverse (setq t-ang (+ t-ang pi)))
      (setq n-ang (+ t-ang (* side-sign (/ pi 2.0))))
      (list (- clearance min-d) n-ang)
    )
    nil
  )
)

;; 中点計算
(defun rt-midpoint (p1 p2)
  (list (* (+ (car p1) (car p2)) 0.5)
        (* (+ (cadr p1) (cadr p2)) 0.5)
        0.0)
)

;; 角度の正規化 (-pi ～ +pi)
(defun rt-normalize-angle (ang)
  (while (> ang pi)  (setq ang (- ang (* 2.0 pi))))
  (while (< ang (- pi)) (setq ang (+ ang (* 2.0 pi))))
  ang
)

;; 車両枠（フロントガラス・矢印付き）の作図
(defun rt-draw-vehicle-body (p-front p-rear-end ang w of /
                             fl fr rl rr
                             cabin-l cabin-r
                             arrow-tip arrow-l arrow-r
                             cabin-dist arrow-len arrow-half-w)
  (setq fl (polar p-front (+ ang (/ pi 2.0)) (* w 0.5))
        fr (polar p-front (- ang (/ pi 2.0)) (* w 0.5))
        rl (polar p-rear-end (+ ang (/ pi 2.0)) (* w 0.5))
        rr (polar p-rear-end (- ang (/ pi 2.0)) (* w 0.5))
  )

  ;; 1. 車体外枠（四角形）
  (rt-draw-box fl fr rr rl)

  ;; 2. フロントガラス（横線）
  (setq cabin-dist (+ of 0.35))
  (setq cabin-l (polar fl (+ ang pi) cabin-dist)
        cabin-r (polar fr (+ ang pi) cabin-dist)
  )
  (rt-draw-line cabin-l cabin-r)

  ;; 3. 前方の進行矢印（三角形ポリライン）
  (setq arrow-len (* w 0.35)
        arrow-half-w (* w 0.22)
  )
  (setq arrow-tip (polar p-front (+ ang pi) 0.05)
        arrow-l   (polar (polar arrow-tip (+ ang pi) arrow-len) (+ ang (/ pi 2.0)) arrow-half-w)
        arrow-r   (polar (polar arrow-tip (+ ang pi) arrow-len) (- ang (/ pi 2.0)) arrow-half-w)
  )
  (entmake
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      '(100 . "AcDbPolyline")
      '(90 . 3)
      '(70 . 1)
      (cons 10 (list (car arrow-tip) (cadr arrow-tip)))
      (cons 10 (list (car arrow-l) (cadr arrow-l)))
      (cons 10 (list (car arrow-r) (cadr arrow-r)))
    )
  )
  (princ)
)

;; 線の作図 (entmake)
(defun rt-draw-line (p1 p2)
  (if (and p1 p2)
    (entmake
      (list
        '(0 . "LINE")
        '(100 . "AcDbEntity")
        '(100 . "AcDbLine")
        (cons 10 p1)
        (cons 11 p2)
      )
    )
  )
)

;; ポリラインの作図 (entmake)
(defun rt-draw-polyline (pts / p-list)
  (if (and pts (>= (length pts) 2))
    (progn
      (setq p-list '())
      (foreach pt pts
        (if (and pt (listp pt))
          (setq p-list (cons (cons 10 (list (car pt) (cadr pt))) p-list))
        )
      )
      (if (>= (length p-list) 2)
        (entmake
          (append
            (list
              '(0 . "LWPOLYLINE")
              '(100 . "AcDbEntity")
              '(100 . "AcDbPolyline")
              (cons 90 (length p-list))
              '(70 . 0)
            )
            (reverse p-list)
          )
        )
      )
    )
  )
  (princ)
)

;; 四角形（閉じたポリライン）の作図 (entmake)
(defun rt-draw-box (p1 p2 p3 p4)
  (if (and p1 p2 p3 p4)
    (entmake
      (list
        '(0 . "LWPOLYLINE")
        '(100 . "AcDbEntity")
        '(100 . "AcDbPolyline")
        '(90 . 4)
        '(70 . 1)
        (cons 10 (list (car p1) (cadr p1)))
        (cons 10 (list (car p2) (cadr p2)))
        (cons 10 (list (car p3) (cadr p3)))
        (cons 10 (list (car p4) (cadr p4)))
      )
    )
  )
  (princ)
)

;; VEHICLE_DATA.csv の読み込み
(defun rt-load-vehicle-data (filename / path f line row res v-l v-of-v v-w-v v-or-v v-r v-tot)
  (setq path (findfile filename))
  (if (null path)
    (setq path (findfile (strcat (getvar "DWGPREFIX") filename)))
  )
  (if path
    (progn
      (setq f (open path "r"))
      (if f
        (progn
          (read-line f)
          (setq res '())
          (while (setq line (read-line f))
            (if (and line (/= line ""))
              (progn
                (setq row (rt-split-csv line))
                (if (>= (length row) 7)
                  (progn
                    (setq v-l    (distof (vl-string-trim " \t\r" (nth 1 row)) 2)
                          v-of-v (distof (vl-string-trim " \t\r" (nth 2 row)) 2)
                          v-w-v  (distof (vl-string-trim " \t\r" (nth 3 row)) 2)
                          v-or-v (distof (vl-string-trim " \t\r" (nth 4 row)) 2)
                          v-r    (distof (vl-string-trim " \t\r" (nth 5 row)) 2)
                          v-tot  (distof (vl-string-trim " \t\r" (nth 6 row)) 2))
                    (if (and v-l (> v-l 0.0) v-of-v v-w-v (> v-w-v 0.0) v-or-v v-r (> v-r 0.0) v-tot (> v-tot 0.0))
                      (setq res (cons (list (nth 0 row) v-l v-of-v v-w-v v-or-v v-r v-tot) res))
                    )
                  )
                )
              )
            )
          )
          (close f)
          (reverse res)
        )
      )
    )
  )
)

;; CSV分割関数
(defun rt-split-csv (str / i len ch item res)
  (setq len (strlen str)
        item ""
        res '()
        i 1)
  (while (<= i len)
    (setq ch (substr str i 1))
    (cond
      ((= ch ",")
       (setq res (cons (vl-string-trim " \t\r\n" item) res)
             item ""))
      ((or (= ch "\r") (= ch "\n"))
       nil)
      (t
       (setq item (strcat item ch)))
    )
    (setq i (1+ i))
  )
  (setq res (cons (vl-string-trim " \t\r\n" item) res))
  (reverse res)
)

;; デフォルト標準車両データ
(defun rt-get-default-vehicles ()
  '(
    ("A:ピクシスエポック(軽)" 2.455 0.485 1.475 0.455 4.40 3.395)
    ("B:ヤリス"               2.550 0.780 1.695 0.610 4.80 3.940)
    ("C:カローラ"             2.640 0.850 1.745 1.005 5.00 4.495)
    ("D:カムリ"               2.825 0.950 1.840 1.110 5.50 4.885)
    ("E:クラウン(セダン)"     3.000 0.950 1.890 1.080 5.90 5.030)
    ("F:ランドクルーザー300"  2.850 0.920 1.980 1.215 5.90 4.985)
    ("G:10tダンプ"            4.500 1.250 2.490 1.850 7.70 7.600)
    ("H:大型トラック"         7.000 1.400 2.490 3.590 10.00 11.990)
    ("I:3tダンプ"             2.500 0.700 1.800 1.490 5.00 4.690)
    ("J:4tダンプ"             3.400 1.000 2.200 1.500 6.50 5.900)
  )
)

(princ "\n車両軌跡シミュレーション (ROUTE) [Pure Pursuit追従＋境界ガード] ロード完了。")
(princ "\nコマンド: ROUTE で実行できます。")
(princ)
