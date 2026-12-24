# ==============================================================================
# AutoLISP ツール案内・実行メニュー GUI (TOOL_MENU.ps1)
# ==============================================================================
param(
    [string]$DataPath,
    [string]$ResultPath,
    [switch]$AutoSelectFirst
)

Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing

[System.Windows.Forms.Application]::EnableVisualStyles()

if (-not (Test-Path -Path $DataPath)) {
    exit 1
}

# AutoLISP (Shift-JIS / CP932) から出力されたテキストデータを読み込む
$enc932 = [System.Text.Encoding]::GetEncoding(932)
$lines = [System.IO.File]::ReadAllLines($DataPath, $enc932)

$toolList = @()
$i = 0
while ($i -lt $lines.Length) {
    if ($lines[$i] -eq "---TOOL_START---" -and ($i + 5) -lt $lines.Length) {
        $toolList += [PSCustomObject]@{
            title = $lines[$i + 1]
            cmd   = $lines[$i + 2]
            file  = $lines[$i + 3]
            desc1 = $lines[$i + 4]
            desc2 = $lines[$i + 5]
        }
        $i += 6
    } else {
        $i++
    }
}

if ($toolList.Count -eq 0) {
    exit 1
}

# メインフォーム設定
$form = New-Object System.Windows.Forms.Form
$form.Text = "AutoLISP ツール案内・実行メニュー"
$form.ClientSize = New-Object System.Drawing.Size(860, 600)
$form.StartPosition = [System.Windows.Forms.FormStartPosition]::CenterScreen
$form.FormBorderStyle = [System.Windows.Forms.FormBorderStyle]::FixedDialog
$form.MaximizeBox = $false
$form.MinimizeBox = $false
$form.ShowInTaskbar = $true
$form.TopMost = $true
$form.KeyPreview = $true

# フォント設定（文字サイズ拡大）
$fontBase = New-Object System.Drawing.Font("Yu Gothic UI", 11, [System.Drawing.FontStyle]::Regular)
$fontBold = New-Object System.Drawing.Font("Yu Gothic UI", 11, [System.Drawing.FontStyle]::Bold)
$fontCmd  = New-Object System.Drawing.Font("Yu Gothic UI", 12, [System.Drawing.FontStyle]::Bold)
$fontMono = New-Object System.Drawing.Font("MS Gothic", 11.5, [System.Drawing.FontStyle]::Regular)

$form.Font = $fontBase

# 上部案内ラベル
$lblGuide = New-Object System.Windows.Forms.Label
$lblGuide.Location = New-Object System.Drawing.Point(25, 18)
$lblGuide.Size = New-Object System.Drawing.Size(810, 26)
$lblGuide.Text = "使いたいツールを選択して「実 行」を押すか、ダブルクリックしてください:"
$lblGuide.Font = $fontBold
$form.Controls.Add($lblGuide)

# ツール一覧リストボックス
$listBox = New-Object System.Windows.Forms.ListBox
$listBox.Location = New-Object System.Drawing.Point(25, 50)
$listBox.Size = New-Object System.Drawing.Size(810, 250)
$listBox.Font = $fontMono
$listBox.ItemHeight = 24
$listBox.IntegralHeight = $false

foreach ($t in $toolList) {
    [void]$listBox.Items.Add($t.title)
}
$form.Controls.Add($listBox)

# 詳細情報グループボックス
$grpDetail = New-Object System.Windows.Forms.GroupBox
$grpDetail.Location = New-Object System.Drawing.Point(25, 315)
$grpDetail.Size = New-Object System.Drawing.Size(810, 190)
$grpDetail.Text = " 選択したツールの詳細 "
$grpDetail.Font = $fontBold

# コマンド名とファイル名
$lblCmd = New-Object System.Windows.Forms.Label
$lblCmd.Location = New-Object System.Drawing.Point(20, 32)
$lblCmd.Size = New-Object System.Drawing.Size(770, 30)
$lblCmd.Font = $fontCmd
$lblCmd.ForeColor = [System.Drawing.Color]::FromArgb(0, 70, 140)
$grpDetail.Controls.Add($lblCmd)

# 説明1
$lblDesc1 = New-Object System.Windows.Forms.Label
$lblDesc1.Location = New-Object System.Drawing.Point(20, 72)
$lblDesc1.Size = New-Object System.Drawing.Size(770, 48)
$lblDesc1.Font = $fontBase
$grpDetail.Controls.Add($lblDesc1)

# 説明2
$lblDesc2 = New-Object System.Windows.Forms.Label
$lblDesc2.Location = New-Object System.Drawing.Point(20, 126)
$lblDesc2.Size = New-Object System.Drawing.Size(770, 48)
$lblDesc2.Font = $fontBase
$grpDetail.Controls.Add($lblDesc2)

$form.Controls.Add($grpDetail)

# 詳細表示の更新
$updateDetail = {
    $idx = $listBox.SelectedIndex
    if ($idx -ge 0 -and $idx -lt $toolList.Count) {
        $item = $toolList[$idx]
        $lblCmd.Text = "【コマンド名: " + $item.cmd + "】  (ファイル: " + $item.file + ")"
        $lblDesc1.Text = $item.desc1
        $lblDesc2.Text = $item.desc2
    }
}

$listBox.add_SelectedIndexChanged({
    & $updateDetail
})

# 実行アクション
$doExecute = {
    $idx = $listBox.SelectedIndex
    if ($idx -ge 0) {
        [System.IO.File]::WriteAllText($ResultPath, $idx.ToString(), [System.Text.Encoding]::ASCII)
        $form.Close()
    }
}

# ダブルクリックで即実行
$listBox.add_DoubleClick({
    & $doExecute
})

# Enterキーで実行、Escで閉じる
$listBox.add_KeyDown({
    param($sender, $e)
    if ($e.KeyCode -eq [System.Windows.Forms.Keys]::Enter) {
        $e.Handled = $true
        $e.SuppressKeyPress = $true
        & $doExecute
    }
})

$form.add_KeyDown({
    param($sender, $e)
    if ($e.KeyCode -eq [System.Windows.Forms.Keys]::Escape) {
        $form.Close()
    }
})

# ボタン配置
$btnRun = New-Object System.Windows.Forms.Button
$btnRun.Location = New-Object System.Drawing.Point(270, 525)
$btnRun.Size = New-Object System.Drawing.Size(150, 46)
$btnRun.Text = "実 行 (Run)"
$btnRun.Font = $fontBold
$btnRun.BackColor = [System.Drawing.Color]::FromArgb(235, 245, 255)
$btnRun.FlatStyle = [System.Windows.Forms.FlatStyle]::System
$btnRun.add_Click({
    & $doExecute
})
$form.Controls.Add($btnRun)

$btnClose = New-Object System.Windows.Forms.Button
$btnClose.Location = New-Object System.Drawing.Point(440, 525)
$btnClose.Size = New-Object System.Drawing.Size(150, 46)
$btnClose.Text = "閉じる (Close)"
$btnClose.Font = $fontBase
$btnClose.FlatStyle = [System.Windows.Forms.FlatStyle]::System
$btnClose.add_Click({
    $form.Close()
})
$form.Controls.Add($btnClose)

# 初期フォーカスと初期選択
$form.add_Shown({
    if ($listBox.Items.Count -gt 0) {
        $listBox.SelectedIndex = 0
        & $updateDetail
    }
    $listBox.Focus()
    if ($AutoSelectFirst) {
        & $doExecute
    }
})

[void]$form.ShowDialog()
