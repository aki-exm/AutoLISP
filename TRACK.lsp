;;; ========================================================================
;;; JASO規格準拠 自動車旋回軌跡図作図ツール (TRACK.lsp)
;;;
;;; [概要]
;;; 自動車技術会規格 JASO Z 006（自動車旋回軌跡試験方法）に準拠した、
;;; 役所協議（都市計画法33条、道路位置指定、消防活動空地、車庫証明等）
;;; に提出可能な厳密幾何計算による自動車旋回軌跡図を完全自動で作図します。
;;;
;;; [特徴]
;;; 1. ミリメートル(mm)図面対応（作図倍率1000倍）
;;; 2. 2段階配置方式:
;;;    ・ステップ1: 軌跡線（4本）＋車体枠（5姿勢）がマウスにリアルタイム追従。
;;;                 進入位置（1クリック目）と進行方向（2クリック目）を決定。
;;;    ・ステップ2: 諸元表の配置位置（左上点）をクリック（Enterで自動最適配置）。
;;; 3. ActiveX (VLA) エンジン搭載による100%確実作図（文字スタイル高さ制限を完全回避）
;;; 4. 本物のCAD水平罫線で美しく区切られた「JASO旋回軌跡諸元表」（メートル表記）
;;; 5. VEHICLE_DATA.csv（全10車種）と連動（CSV不在時は内蔵データで安全動作）
;;;
;;; [コマンド] TRACK
;;; ========================================================================

(vl-load-com)

(defun c:TRACK (/ *error* vehicles sel v
                  m-name m-len m-of m-w m-or m-rmin m-total
                  v-len v-of v-w v-or v-rmin total-len
                  d1 dout din rout rin-wheel cf inner-diff
                  m-rout m-inner-diff
                  dir-str turn-dir turn-sign angle-deg turn-rad steer-val
                  theta0 dist-app dist-ext
                  p-front-start p-start p-r0 o-pt r-rear-center
                  pts-out pts-wf-out pts-wr-in pts-in
                  psi cur-head cur-pr
                  blk-track last-ent ent-data ins-pt ins-rot ins-pt-wcs pre-last
                  p-table local-tx local-ty i default-sel
                  old_osmode old_cmdecho old_attdia old_attreq undo_started)

  ;; ================================
  ;; エラーハンドラー
  ;; ================================
  (defun *error* (msg)
    (if undo_started
      (progn
        (command "._UNDO" "_End")
        (setq undo_started nil)
      )
    )
    (if old_osmode (setvar "OSMODE" old_osmode))
    (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
    (if old_attdia (setvar "ATTDIA" old_attdia))
    (if old_attreq (setvar "ATTREQ" old_attreq))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*exit*,*ユーザーによる中断*")))
      (princ (strcat "\n[エラー]: " msg))
    )
    (princ "\n[TRACK] 終了しました。")
    (princ)
  )

  ;; ================================
  ;; 初期設定・環境退避
  ;; ================================
  (setq old_cmdecho (getvar "CMDECHO"))
  (setq old_osmode  (getvar "OSMODE"))
  (setq old_attdia  (getvar "ATTDIA"))
  (setq old_attreq  (getvar "ATTREQ"))
  (setvar "CMDECHO" 0)
  (setvar "ATTDIA" 0)
  (setvar "ATTREQ" 0)

  (princ "\n=======================================================")
  (princ "\n【TRACK】JASO Z 006 自動車旋回軌跡図 作図ツール")
  (princ "\n  [mm単位作図 (1000倍) / 2段階配置方式]")
  (princ "\n=======================================================")

  ;; ================================
  ;; 車両データの取得 (CSV優先、フォールバック内蔵)
  ;; ================================
  (setq vehicles (tr-load-vehicle-csv))
  (if (null vehicles)
    (setq vehicles (tr-get-default-vehicles))
  )

  ;; 車両リストの表示
  (princ "\n--- 登録車両リスト ---")
  (setq i 1)
  (foreach item vehicles
    (princ (strcat "\n " (itoa i) ": " (car item)))
    (setq i (1+ i))
  )

  ;; 車両選択
  (setq v nil)
  (setq default-sel 7) ; 10tダンプをデフォルト推奨
  (if (> default-sel (length vehicles)) (setq default-sel 1))

  (while (and (null v)
              (setq sel (getint (strcat "\n車両番号を選択 [1-" (itoa (length vehicles)) "] <" (itoa default-sel) ">: "))))
    (if (and (>= sel 1) (<= sel (length vehicles)))
      (setq v (nth (1- sel) vehicles))
      (princ (strcat "\n1 から " (itoa (length vehicles)) " の範囲で入力してください。"))
    )
  )
  (if (null v)
    (setq v (nth (1- default-sel) vehicles))
  )

  (if v
    (progn
      ;; 元の諸元値（メートル単位）
      (setq m-name    (nth 0 v)
            m-len     (nth 1 v)
            m-of      (nth 2 v)
            m-w       (nth 3 v)
            m-or      (nth 4 v)
            m-rmin    (nth 5 v)
            m-total   (nth 6 v)
      )

      ;; 作図用諸元値（ミリメートル単位: 1000倍）
      (setq v-len     (* m-len 1000.0)
            v-of      (* m-of 1000.0)
            v-w       (* m-w 1000.0)
            v-or      (* m-or 1000.0)
            v-rmin    (* m-rmin 1000.0)
            total-len (* m-total 1000.0)
      )

      (princ (strcat "\n選択車両: " m-name))
      (princ (strcat " (軸距L=" (rtos m-len 2 3) "m, 全幅W=" (rtos m-w 2 3) "m, Rmin=" (rtos m-rmin 2 2) "m)"))

      ;; ================================
      ;; 旋回方向と旋回角度の指定
      ;; ================================
      (initget "R L")
      (setq dir-str (getkword "\n旋回方向を選択 [右折(R) / 左折(L)] <R>: "))
      (if (null dir-str) (setq dir-str "R"))
      (if (= (strcase dir-str) "R")
        (setq turn-dir "右折"
              turn-sign -1.0)
        (setq turn-dir "左折"
              turn-sign 1.0)
      )

      (setq angle-deg (getreal "\n旋回角度を入力 (度) [30-180] <90>: "))
      (if (null angle-deg) (setq angle-deg 90.0))
      (if (< angle-deg 10.0) (setq angle-deg 10.0))
      (if (> angle-deg 270.0) (setq angle-deg 270.0))
      (setq turn-rad (* (/ angle-deg 180.0) pi turn-sign))

      ;; ================================
      ;; JASO Z 006 幾何寸法の厳密計算 (mm単位)
      ;; ================================
      (setq cf 120.0) ; 外側前輪タイヤ中心から車体外側面までの実務標準離隔 (120mm)
      (if (> (abs (- (* v-rmin v-rmin) (* v-len v-len))) 0.001)
        (setq d1 (sqrt (- (* v-rmin v-rmin) (* v-len v-len))))
        (setq d1 (* v-rmin 0.8))
      )
      (setq dout (+ d1 cf))
      (setq din  (- dout v-w))
      (setq rout (sqrt (+ (* dout dout) (* (+ v-len v-of) (+ v-len v-of)))))
      (setq rin-wheel (+ din cf))
      (setq inner-diff (- v-rmin rin-wheel))

      ;; メートル表示用の計算値
      (setq m-rout (/ rout 1000.0))
      (setq m-inner-diff (/ inner-diff 1000.0))

      ;; 後車軸中心から旋回中心 O までの半径 (mm)
      (setq r-rear-center (/ (+ dout din) 2.0))

      ;; 直線長設定（進入直線・退出直線ともに車両全長分 mm）
      (setq dist-app total-len)
      (setq dist-ext total-len)

      ;; ================================
      ;; ローカル座標系の幾何配置（挿入基点 = 進入開始時の前バンパー中央 (0,0,0)）
      ;; ================================
      (setq theta0 0.0) ; ブロック内は +X 軸方向を進入進行方向とする
      (setq p-front-start '(0.0 0.0 0.0))
      (setq p-start (list (- (+ v-len v-of)) 0.0 0.0)) ; 進入開始時の後車軸中心
      (setq p-r0 (list (- dist-app (+ v-len v-of)) 0.0 0.0)) ; 旋回開始時の後車軸中心 = (v-or, 0, 0)
      (setq o-pt (list (car p-r0) (* turn-sign r-rear-center) 0.0)) ; 旋回中心 O

      ;; ================================
      ;; 画層の自動準備
      ;; ================================
      (tr-create-layer "TRACK-BODY"      7) ; 車体枠（白/黒）
      (tr-create-layer "TRACK-OUT"       1) ; 車体最外端（赤）
      (tr-create-layer "TRACK-WHEEL-OUT" 5) ; 外側前輪（青）
      (tr-create-layer "TRACK-WHEEL-IN"  3) ; 内側後輪（緑）
      (tr-create-layer "TRACK-IN"        4) ; 車体最内端（シアン）
      (tr-create-layer "TRACK-TEXT"      2) ; 諸元テキスト（黄）

      ;; ================================
      ;; 【ステップ1用】軌跡本体ブロックの定義 (entmake)
      ;; ================================
      (setq blk-track (strcat "TRACK_BODY_" (rtos (rem (getvar "MILLISECS") 1000000) 2 0)))

      (entmake
        (list
          '(0 . "BLOCK")
          '(100 . "AcDbEntity")
          '(100 . "AcDbBlockBegin")
          (cons 2 blk-track)
          '(70 . 2) ; 分解可能 (Explodable)
          (cons 10 '(0.0 0.0 0.0)) ; 挿入基準点: 車両前端中央
        )
      )

      ;; 1. 4大軌跡線の座標列計算 & ブロック内作図 (mm)
      (setq pts-out (tr-calc-trajectory-pts
                      p-start theta0 dist-app dist-ext o-pt
                      turn-sign turn-rad (+ v-len v-of) (* v-w 0.5) (* turn-sign -1.0)))
      (setq pts-wf-out (tr-calc-trajectory-pts
                         p-start theta0 dist-app dist-ext o-pt
                         turn-sign turn-rad v-len (- (* v-w 0.5) cf) (* turn-sign -1.0)))
      (setq pts-wr-in (tr-calc-trajectory-pts
                        p-start theta0 dist-app dist-ext o-pt
                        turn-sign turn-rad 0.0 (- (* v-w 0.5) cf) turn-sign))
      (setq pts-in (tr-calc-trajectory-pts
                     p-start theta0 dist-app dist-ext o-pt
                     turn-sign turn-rad 0.0 (* v-w 0.5) turn-sign))

      (tr-draw-polyline pts-out      "TRACK-OUT")
      (tr-draw-polyline pts-wf-out   "TRACK-WHEEL-OUT")
      (tr-draw-polyline pts-wr-in    "TRACK-WHEEL-IN")
      (tr-draw-polyline pts-in       "TRACK-IN")

      ;; 2. 車体枠の作図（計5姿勢, mm）
      ;; 前輪操舵角（右折時は時計回り・マイナス、左折時は反時計回り・プラス）
      (setq steer-val (* turn-sign (atan (/ v-len d1))))

      ;; 姿勢1: 進入開始端 (直進舵角0)
      (tr-draw-vehicle-pose p-start theta0 v-len v-of v-w v-or 0.0)

      ;; 姿勢2: 旋回突入点 (psi = 0)
      (tr-draw-vehicle-pose p-r0 theta0 v-len v-of v-w v-or steer-val)

      ;; 姿勢3: 旋回中間点 (psi = turn-rad / 2)
      (setq psi (/ turn-rad 2.0)
            cur-head (+ theta0 psi)
            cur-pr (polar o-pt (- cur-head (* turn-sign (/ pi 2.0))) r-rear-center))
      (tr-draw-vehicle-pose cur-pr cur-head v-len v-of v-w v-or steer-val)

      ;; 姿勢4: 旋回脱出点 (psi = turn-rad)
      (setq psi turn-rad
            cur-head (+ theta0 psi)
            cur-pr (polar o-pt (- cur-head (* turn-sign (/ pi 2.0))) r-rear-center))
      (tr-draw-vehicle-pose cur-pr cur-head v-len v-of v-w v-or steer-val)

      ;; 姿勢5: 退出完了端 (直進舵角0)
      (setq cur-pr (polar cur-pr cur-head dist-ext))
      (tr-draw-vehicle-pose cur-pr cur-head v-len v-of v-w v-or 0.0)

      ;; 軌跡ブロック定義終了
      (entmake
        (list
          '(0 . "ENDBLK")
          '(100 . "AcDbBlockEnd")
        )
      )

      ;; ================================
      ;; UNDO開始
      ;; ================================
      (command "._UNDO" "_Begin")
      (setq undo_started t)

      ;; ================================
      ;; ステップ1: 軌跡本体のリアルタイム・プレビュー配置
      ;; ================================
      (princ "\n-------------------------------------------------------")
      (princ "\n【ステップ1: 軌跡の配置】")
      (princ "\n 1. マウスを動かすと軌跡が追従プレビュー表示されます。")
      (princ "\n    道路に進入位置（車の先頭位置）を合わせてクリックしてください。")
      (princ "\n 2. 続けてマウスを進行方向（道路の向き）に向けてクリックしてください。")
      (princ "\n-------------------------------------------------------")

      (setvar "CMDECHO" 1)
      (setvar "OSMODE" old_osmode)
      (setq pre-last (entlast))

      ;; 尺度1.0でブロック挿入（ユーザーが完了するまで動的にpause待機）
      (command "._-INSERT" blk-track "_Scale" 1.0)
      (while (> (getvar "CMDACTIVE") 0)
        (command pause)
      )
      (setvar "CMDECHO" 0)
      (setvar "OSMODE" 0)

      ;; 挿入位置と回転角度を取得してから分解
      (setq last-ent (entlast))
      (setq ins-pt nil ins-rot 0.0)
      (if (and last-ent (not (equal pre-last last-ent)))
        (progn
          (setq ent-data (entget last-ent))
          (setq ins-pt (cdr (assoc 10 ent-data)))
          (setq ins-pt-wcs (trans ins-pt last-ent 0))
          (setq ins-rot (cdr (assoc 50 ent-data)))
          (command "._EXPLODE" last-ent)
          (while (> (getvar "CMDACTIVE") 0) (command ""))
        )
        (progn
          (princ "\n[TRACK] 配置がキャンセルされました。")
          (exit)
        )
      )

      ;; ================================
      ;; ステップ2: 諸元表の配置（クリックまたはEnter自動配置）
      ;; ================================
      (princ "\n-------------------------------------------------------")
      (princ "\n【ステップ2: 諸元表の配置】")
      (princ "\n 画面上の空きスペース（諸元表の左上点）をクリックしてください。")
      (princ "\n [Enterキーを押すと軌跡の横に自動配置されます]")
      (princ "\n-------------------------------------------------------")

      (setvar "OSMODE" old_osmode)
      (setq p-table (getpoint "\n諸元表の配置位置（左上点）を指定 [Enterで自動配置]: "))
      (setvar "OSMODE" 0)

      ;; 座標変換（UCSからWCSへ）およびEnter時の自動配置計算
      (if p-table
        (setq p-table (trans p-table 1 0))
        (progn
          (setq local-tx (* dist-app 0.2))
          (if (= turn-sign -1.0)
            (setq local-ty (+ (* v-w 0.5) 2000.0 8.715))
            (setq local-ty (- (- (* v-w 0.5)) 2000.0))
          )
          (setq p-table
            (list
              (+ (car ins-pt-wcs) (- (* local-tx (cos ins-rot)) (* local-ty (sin ins-rot))))
              (+ (cadr ins-pt-wcs) (+ (* local-tx (sin ins-rot)) (* local-ty (cos ins-rot))))
              0.0
            )
          )
          (princ "\n[諸元表を軌跡の横に自動配置しました]")
        )
      )

      ;; 諸元表用画層のフリーズ解除・表示ONを確実化
      (vl-catch-all-apply
        '(lambda ()
           (command "._LAYER" "_Thaw" "TRACK-TEXT" "_On" "TRACK-TEXT" "_Unlock" "TRACK-TEXT" "")
         )
        nil
      )

      ;; 諸元表の作図実行
      (if p-table
        (tr-draw-spec-table p-table m-name m-len m-of m-w m-or m-rmin m-total
                            m-rout m-inner-diff turn-dir angle-deg)
      )

      (command "._UNDO" "_End")
      (setq undo_started nil)

      (princ "\n=======================================================")
      (princ "\n[成功] 旋回軌跡図および諸元表の作図がすべて完了しました！")
      (princ (strcat "\n・車種名      : " m-name))
      (princ (strcat "\n・最小回転半径: " (rtos m-rmin 2 2) " m (外側前輪)"))
      (princ (strcat "\n・車体最外半径: " (rtos m-rout 2 2) " m (前オーバーハング角)"))
      (princ (strcat "\n・内輪差      : " (rtos m-inner-diff 2 2) " m"))
      (princ "\n=======================================================")
    )
  )

  (*error* nil)
  (princ)
)

;; ========================================================================
;; サポート関数群
;; ========================================================================

;; 軌跡線の座標列計算（進入直線 ＋ 旋回円弧 ＋ 退出直線, mm単位）
(defun tr-calc-trajectory-pts (p-start theta0 dist-app dist-ext o-pt
                               turn-sign turn-rad x-offset y-offset side-sign /
                               pts p-r0 p-app-start p-rot-start p-rot-end p-ext-end
                               num-steps d-step cur-step cur-psi cur-head cur-pr
                               pt-now norm-ang)
  (setq pts '())

  ;; 旋回開始時の後車軸位置
  (setq p-r0 (polar p-start theta0 dist-app))

  ;; 1. 進入直線部（開始点 -> 旋回開始点）
  (setq norm-ang (+ theta0 (* side-sign (/ pi 2.0))))
  (setq p-app-start (polar (polar p-start theta0 x-offset) norm-ang y-offset))
  (setq p-rot-start (polar (polar p-r0 theta0 x-offset) norm-ang y-offset))
  (setq pts (cons p-app-start pts))

  ;; 2. 旋回円弧部（サンプリング生成）
  (setq num-steps (max 15 (fix (* (abs turn-rad) 30.0)))) ; 2度～3度刻み
  (setq d-step (/ turn-rad (float num-steps)))
  (setq cur-step 0)

  (while (<= cur-step num-steps)
    (setq cur-psi (* cur-step d-step)
          cur-head (+ theta0 cur-psi)
          cur-pr (polar o-pt (- cur-head (* turn-sign (/ pi 2.0))) (distance o-pt p-r0))
          norm-ang (+ cur-head (* side-sign (/ pi 2.0)))
          pt-now (polar (polar cur-pr cur-head x-offset) norm-ang y-offset)
    )
    (setq pts (cons pt-now pts))
    (setq cur-step (1+ cur-step))
  )

  ;; 3. 退出直線部
  (setq cur-head (+ theta0 turn-rad)
        cur-pr (polar o-pt (- cur-head (* turn-sign (/ pi 2.0))) (distance o-pt p-r0))
        norm-ang (+ cur-head (* side-sign (/ pi 2.0)))
        p-rot-end (polar (polar cur-pr cur-head x-offset) norm-ang y-offset)
        p-ext-end (polar p-rot-end cur-head dist-ext)
  )
  (setq pts (cons p-ext-end pts))

  (reverse pts)
)

;; 車体枠および操舵輪・矢印の作図 (mm単位)
(defun tr-draw-vehicle-pose (p-rear-center head-ang l-val of-val w-val or-val steer-ang /
                             fl fr rl rr
                             p-front-center p-front-end p-rear-end
                             tire-len tire-w
                             f-axle-l f-axle-r r-axle-l r-axle-r
                             arrow-tip arrow-l arrow-r arrow-len arrow-w
                             cabin-l cabin-r)
  (setq p-front-center (polar p-rear-center head-ang l-val)
        p-rear-end     (polar p-rear-center (+ head-ang pi) or-val)
        p-front-end    (polar p-front-center head-ang of-val)
  )

  (setq fl (polar p-front-end (+ head-ang (/ pi 2.0)) (* w-val 0.5))
        fr (polar p-front-end (- head-ang (/ pi 2.0)) (* w-val 0.5))
        rl (polar p-rear-end (+ head-ang (/ pi 2.0)) (* w-val 0.5))
        rr (polar p-rear-end (- head-ang (/ pi 2.0)) (* w-val 0.5))
  )

  ;; 1. 車体外枠四角形
  (tr-draw-closed-poly (list fl fr rr rl) "TRACK-BODY")

  ;; 2. キャビン（フロントガラス）ライン (前OH + 350mm)
  (setq cabin-l (polar fl (+ head-ang pi) (+ of-val 350.0))
        cabin-r (polar fr (+ head-ang pi) (+ of-val 350.0))
  )
  (tr-draw-line cabin-l cabin-r "TRACK-BODY")

  ;; 3. タイヤ作図 (mm単位)
  (setq tire-len (min 1000.0 (max 600.0 (* w-val 0.35)))
        tire-w   (min 300.0  (max 180.0 (* w-val 0.10)))
  )
  ;; 前輪（操舵角 steer-ang 付き）
  (setq f-axle-l (polar p-front-center (+ head-ang (/ pi 2.0)) (- (* w-val 0.5) 120.0))
        f-axle-r (polar p-front-center (- head-ang (/ pi 2.0)) (- (* w-val 0.5) 120.0))
  )
  (tr-draw-tire f-axle-l (+ head-ang steer-ang) tire-len tire-w "TRACK-BODY")
  (tr-draw-tire f-axle-r (+ head-ang steer-ang) tire-len tire-w "TRACK-BODY")

  ;; 後輪（固定角 0）
  (setq r-axle-l (polar p-rear-center (+ head-ang (/ pi 2.0)) (- (* w-val 0.5) 120.0))
        r-axle-r (polar p-rear-center (- head-ang (/ pi 2.0)) (- (* w-val 0.5) 120.0))
  )
  (tr-draw-tire r-axle-l head-ang tire-len tire-w "TRACK-BODY")
  (tr-draw-tire r-axle-r head-ang tire-len tire-w "TRACK-BODY")

  ;; 4. 進行方向矢印（ボンネット中央）
  (setq arrow-len (* w-val 0.35)
        arrow-w   (* w-val 0.20)
        arrow-tip (polar p-front-end (+ head-ang pi) 100.0)
        arrow-l   (polar (polar arrow-tip (+ head-ang pi) arrow-len) (+ head-ang (/ pi 2.0)) (* arrow-w 0.5))
        arrow-r   (polar (polar arrow-tip (+ head-ang pi) arrow-len) (- head-ang (/ pi 2.0)) (* arrow-w 0.5))
  )
  (tr-draw-closed-poly (list arrow-tip arrow-l arrow-r) "TRACK-BODY")
)

;; タイヤ単体の長方形作図 (mm)
(defun tr-draw-tire (p-center ang t-len t-w lay-name / p1 p2 p3 p4 half-l half-w)
  (setq half-l (* t-len 0.5)
        half-w (* t-w 0.5)
  )
  (setq p1 (polar (polar p-center ang half-l) (+ ang (/ pi 2.0)) half-w)
        p2 (polar (polar p-center ang half-l) (- ang (/ pi 2.0)) half-w)
        p3 (polar (polar p-center (+ ang pi) half-l) (- ang (/ pi 2.0)) half-w)
        p4 (polar (polar p-center (+ ang pi) half-l) (+ ang (/ pi 2.0)) half-w)
  )
  (tr-draw-closed-poly (list p1 p2 p3 p4) lay-name)
)

;; 諸元表の作図（mm図面対応：文字高350mm、CAD罫線表、数値はm表記）
(defun tr-draw-spec-table (pt v-name len-val of-val w-val or-val rmin-val total-val rout-val in-diff-val dir deg /
                           h line-space gap top-margin left-margin
                           cur-y box-w box-h p-br max-len l-len sep-y
                           title-str mid-lines note-lines)
  (setq h 0.35)  ; 標準文字高さ (0.35m: 1/1000縮小版)
  (setq line-space (* h 1.7)) ; 595mm
  (setq gap (* h 0.7))        ; 245mm
  (setq top-margin (* h 1.2)) ; 420mm
  (setq left-margin (* h 1.5)) ; 525mm

  (setq title-str "【JASO Z 006 自動車旋回軌跡諸元】")
  (setq mid-lines
    (list
      (strcat "・対象車種      : " v-name)
      (strcat "・車両全長 (L)  : " (rtos total-val 2 3) " m")
      (strcat "・車体全幅 (W)  : " (rtos w-val 2 3) " m")
      (strcat "・ホイールベース: " (rtos len-val 2 3) " m")
      (strcat "・前 / 後OH     : " (rtos of-val 2 3) " m / " (rtos or-val 2 3) " m")
      (strcat "・最小回転半径 R: " (rtos rmin-val 2 3) " m (外側前輪)")
      (strcat "・最外通過半径  : " (rtos rout-val 2 3) " m (車体前外端)")
      (strcat "・内輪差        : " (rtos in-diff-val 2 3) " m")
      (strcat "・旋回条件      : " dir " " (rtos deg 2 1) "%%d")
    )
  )
  (setq note-lines
    (list
      " ※赤線: 車体最外端軌跡 / 青線: 外側前輪軌跡"
      " ※緑線: 内側後輪軌跡   / 水色: 車体最内端軌跡"
    )
  )

  ;; 最長行の文字数（バイト数）を計測して枠幅を動的に算出
  (setq max-len (strlen title-str))
  (foreach line mid-lines
    (setq l-len (strlen line))
    (if (> l-len max-len) (setq max-len l-len))
  )
  (foreach line note-lines
    (setq l-len (strlen line))
    (if (> l-len max-len) (setq max-len l-len))
  )

  ;; 枠幅（文字幅 ＋ 左右余白、最低でも32.0h = 11200mm）
  (setq box-w (max (* h 32.0) (+ (* max-len (* h 0.55)) (* left-margin 2.0))))
  ;; 枠高さ
  (setq box-h (+ top-margin h (* gap 2.0)
                 (* (length mid-lines) line-space)
                 (* gap 2.0)
                 (* (length note-lines) line-space)
                 top-margin))
  (setq p-br (list (+ (car pt) box-w) (- (cadr pt) box-h) 0.0))

  ;; 1. 外枠ボックスの作図
  (tr-draw-closed-poly
    (list pt
          (list (+ (car pt) box-w) (cadr pt) 0.0)
          p-br
          (list (car pt) (- (cadr pt) box-h) 0.0))
    "TRACK-TEXT"
  )

  ;; 2. タイトル文字の作図
  (setq cur-y (- (cadr pt) top-margin h))
  (tr-draw-text (list (+ (car pt) left-margin) cur-y 0.0) title-str h "TRACK-TEXT")

  ;; 3. 第1罫線（タイトルの下、外枠左右端を接続）
  (setq sep-y (- cur-y gap))
  (tr-draw-line (list (car pt) sep-y 0.0)
                (list (+ (car pt) box-w) sep-y 0.0)
                "TRACK-TEXT")

  ;; 4. 諸元項目の作図
  (setq cur-y (- sep-y gap h))
  (foreach line mid-lines
    (tr-draw-text (list (+ (car pt) left-margin) cur-y 0.0) line h "TRACK-TEXT")
    (setq cur-y (- cur-y line-space))
  )

  ;; 5. 第2罫線（諸元項目の下、外枠左右端を接続）
  (setq sep-y (+ cur-y (- line-space gap)))
  (tr-draw-line (list (car pt) sep-y 0.0)
                (list (+ (car pt) box-w) sep-y 0.0)
                "TRACK-TEXT")

  ;; 6. 注釈行の作図
  (setq cur-y (- sep-y gap h))
  (foreach line note-lines
    (tr-draw-text (list (+ (car pt) left-margin) cur-y 0.0) line h "TRACK-TEXT")
    (setq cur-y (- cur-y line-space))
  )
)

;; ========================================================================
;; 基本図形 作図ルーチン（ActiveX最優先・entmakeフォールバック）
;; ========================================================================

;; 画層作成
(defun tr-create-layer (lay-name col-num)
  (if (null (tblsearch "LAYER" lay-name))
    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 lay-name)
        '(70 . 0)
        (cons 62 col-num)
      )
    )
  )
)

;; 開いたポリライン作図 (LWPOLYLINE)
(defun tr-draw-polyline (pts lay-name / p-list)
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
              (cons 8 (if lay-name lay-name "0"))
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
)

;; 閉じたポリライン作図 (LWPOLYLINE)
(defun tr-draw-closed-poly (pts lay-name / p-list acad-obj doc ms arr i poly-obj)
  (if (and pts (>= (length pts) 3))
    (progn
      (setq p-list '())
      (foreach pt pts
        (if (and pt (listp pt))
          (setq p-list (cons (cons 10 (list (car pt) (cadr pt))) p-list))
        )
      )
      (if (null (entmake
                  (append
                    (list
                      '(0 . "LWPOLYLINE")
                      '(100 . "AcDbEntity")
                      (cons 8 (if lay-name lay-name "0"))
                      '(100 . "AcDbPolyline")
                      (cons 90 (length p-list))
                      '(70 . 1)
                    )
                    (reverse p-list)
                  )))
        ;; 万一entmakeが失敗した場合のActiveXフォールバック
        (vl-catch-all-apply
          '(lambda ()
             (setq arr (vlax-make-safearray vlax-vbDouble (cons 0 (1- (* (length pts) 2)))))
             (setq i 0)
             (foreach pt pts
               (vlax-safearray-put-element arr i (car pt))
               (vlax-safearray-put-element arr (1+ i) (cadr pt))
               (setq i (+ i 2))
             )
             (setq acad-obj (vlax-get-acad-object)
                   doc      (vla-get-ActiveDocument acad-obj)
                   ms       (vla-get-ModelSpace doc)
                   poly-obj (vla-addLightWeightPolyline ms arr))
             (vla-put-Closed poly-obj :vlax-true)
             (if lay-name (vla-put-Layer poly-obj lay-name))
           )
          nil
        )
      )
    )
  )
)

;; 線分作図（ブロック定義内でも正しく作図できるentmake最優先・ActiveXフォールバック）
(defun tr-draw-line (p1 p2 lay-name / acad-obj doc ms line-obj)
  (if (and p1 p2)
    (if (null (entmake
                (list
                  '(0 . "LINE")
                  '(100 . "AcDbEntity")
                  '(100 . "AcDbLine")
                  (cons 8 (if lay-name lay-name "0"))
                  (cons 10 p1)
                  (cons 11 p2)
                )))
      (vl-catch-all-apply
        '(lambda ()
           (setq acad-obj (vlax-get-acad-object)
                 doc      (vla-get-ActiveDocument acad-obj)
                 ms       (vla-get-ModelSpace doc)
                 line-obj (vla-addLine ms (vlax-3d-point p1) (vlax-3d-point p2)))
           (if lay-name (vla-put-Layer line-obj lay-name))
         )
        nil
      )
    )
  )
)

;; 単一行テキスト作図（ActiveX最優先・entmakeフォールバック）
(defun tr-draw-text (pt text-str h lay-name / acad-obj doc ms txt-obj)
  (if (and pt text-str (> (strlen text-str) 0))
    (if (vl-catch-all-error-p
          (vl-catch-all-apply
            '(lambda ()
               (setq acad-obj (vlax-get-acad-object)
                     doc      (vla-get-ActiveDocument acad-obj)
                     ms       (vla-get-ModelSpace doc)
                     txt-obj  (vla-addText ms text-str (vlax-3d-point pt) h))
               (if lay-name (vla-put-Layer txt-obj lay-name))
             )
            nil))
      ;; フォールバック (entmake)
      (entmake
        (list
          '(0 . "TEXT")
          '(100 . "AcDbEntity")
          (cons 8 (if lay-name lay-name "0"))
          '(100 . "AcDbText")
          (cons 10 pt)
          (cons 40 h)
          (cons 1 text-str)
        )
      )
    )
  )
)

;; ========================================================================
;; 車両データ読み込み・デフォルトリスト
;; ========================================================================

;; CSVファイルからの読み込み (CSV値はメートル単位)
(defun tr-load-vehicle-csv (/ csv-path fp line tokens res name l of w or-val rmin tot)
  (setq csv-path (findfile "VEHICLE_DATA.csv"))
  (if (null csv-path)
    (setq csv-path (findfile (strcat (getvar "DWGPREFIX") "VEHICLE_DATA.csv")))
  )
  (if csv-path
    (progn
      (setq fp (open csv-path "r"))
      (if fp
        (progn
          (read-line fp) ; ヘッダー行をスキップ
          (setq res '())
          (while (setq line (read-line fp))
            (setq tokens (tr-split-string line ","))
            (if (>= (length tokens) 6)
              (progn
                (setq name   (nth 0 tokens)
                      l      (atof (nth 1 tokens))
                      of     (atof (nth 2 tokens))
                      w      (atof (nth 3 tokens))
                      or-val (atof (nth 4 tokens))
                      rmin   (atof (nth 5 tokens))
                )
                (if (>= (length tokens) 7)
                  (setq tot (atof (nth 6 tokens)))
                  (setq tot (+ l of or-val))
                )
                (if (and (> l 0.0) (> w 0.0) (> rmin 0.0))
                  (setq res (cons (list name l of w or-val rmin tot) res))
                )
              )
            )
          )
          (close fp)
          (reverse res)
        )
      )
    )
  )
)

;; 文字列分割ユーティリティ
(defun tr-split-string (str delim / pos res)
  (setq res '())
  (while (setq pos (vl-string-search delim str))
    (setq res (cons (substr str 1 pos) res))
    (setq str (substr str (+ pos 1 (strlen delim))))
  )
  (setq res (cons str res))
  (reverse res)
)

;; 内蔵デフォルト車両データ（全10車種、メートル単位）
(defun tr-get-default-vehicles ()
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

(princ "\n【TRACK】JASO Z 006 自動車旋回軌跡図作図ツール ロード完了。")
(princ "\nコマンド: TRACK で実行できます。")
(princ)
