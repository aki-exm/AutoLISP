#!/usr/bin/env python3
"""AutoLISP プロジェクトの一括品質検証・一括配布ZIP生成スクリプト.

使い方:
  python3 scripts/check_and_build.py              # 検証のみ（読み取り専用）
  python3 scripts/check_and_build.py --build-zip  # AutoLISP-tools.zip を再生成して検証
"""

import argparse
import glob
import os
import re
import shutil
import subprocess
import sys
import zipfile

ROOT_DIR = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ZIP_PATH = os.path.join(ROOT_DIR, "AutoLISP-tools.zip")
DIST_PATTERNS = [
    "*.lsp",
    "*.dcl",
    "*.ps1",
    "*.csv",
    "*.prj",
    "README.md",
    "CHANGELOG.md",
    "manuals/*.md",
]
PERSONAL_PATH_PATTERNS = [
    re.compile(r"G:\\\\その他のパソコン", re.I),
    re.compile(r"c:[/\\]+Users[/\\]+Owner", re.I),
    re.compile(r"file:///c:/Users", re.I),
]


def get_dist_files():
    files = []
    for pat in DIST_PATTERNS:
        files.extend(glob.glob(os.path.join(ROOT_DIR, pat)))
    return sorted(set(files))


def check_lisp_syntax(text, filename):
    errors = []
    depth = 0
    in_str = False
    in_block = False
    i = 0
    n = len(text)
    line_no = 1

    while i < n:
        c = text[i]
        nxt = text[i + 1] if i + 1 < n else ""
        if c == "\n":
            line_no += 1

        if in_block:
            if c == "|" and nxt == ";":
                in_block = False
                i += 2
                continue
            i += 1
            continue

        if in_str:
            if c == "\\":
                if nxt == "\n":
                    line_no += 1
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue

        if c == ";" and nxt == "|":
            in_block = True
            i += 2
            continue
        if c == ";":
            while i < n and text[i] != "\n":
                i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "(":
            depth += 1
        elif c == ")":
            depth -= 1
            if depth < 0:
                errors.append(f"{filename}:{line_no}: 余分な閉じ括弧 ')' があります")
                return errors
        i += 1

    if in_str:
        errors.append(f"{filename}: 閉じられていない文字列リテラルがあります")
    if in_block:
        errors.append(f"{filename}: 閉じられていないブロックコメント ';|' があります")
    if depth != 0:
        errors.append(f"{filename}: 括弧の数が一致しません (残深さ={depth})")
    return errors


def check_encodings_and_lisp():
    errors = []
    shift_jis_files = sorted(
        glob.glob(os.path.join(ROOT_DIR, "*.lsp"))
        + glob.glob(os.path.join(ROOT_DIR, "*.dcl"))
        + glob.glob(os.path.join(ROOT_DIR, "*.csv"))
    )

    for path in shift_jis_files:
        name = os.path.basename(path)
        raw = open(path, "rb").read()
        try:
            text = raw.decode("cp932")
        except UnicodeDecodeError as exc:
            errors.append(f"{name}: Shift-JIS(cp932) デコード失敗 ({exc})")
            continue

        for idx in range(len(text) - 1):
            b = text[idx].encode("cp932")
            if len(b) == 2 and b[1] == 0x5C and text[idx + 1] == '"':
                errors.append(f"{name}: クォート直前に0x5C終端文字 '{text[idx]}' があります")

        if name.endswith(".lsp"):
            errors.extend(check_lisp_syntax(text, name))

    ps1_path = os.path.join(ROOT_DIR, "TOOL_MENU.ps1")
    if os.path.isfile(ps1_path):
        raw_ps1 = open(ps1_path, "rb").read()
        if not raw_ps1.startswith(b"\xef\xbb\xbf"):
            errors.append("TOOL_MENU.ps1: PowerShell 5.1 文字化け防止のため UTF-8 BOM 付きを維持してください")
        else:
            try:
                raw_ps1.decode("utf-8-sig")
            except UnicodeDecodeError as exc:
                errors.append(f"TOOL_MENU.ps1: UTF-8 デコード失敗 ({exc})")

    return errors


def check_catalog_sync():
    errors = []
    actual_lsps = sorted(os.path.basename(p) for p in glob.glob(os.path.join(ROOT_DIR, "*.lsp")))
    expected_in_menu = sorted(f for f in actual_lsps if f != "TOOL_MENU.lsp")

    tm_text = open(os.path.join(ROOT_DIR, "TOOL_MENU.lsp"), "rb").read().decode("cp932")
    tm_files = sorted(set(re.findall(r'^\s*"[A-Z0-9_-]+"\s+"([^"]+\.lsp)"', tm_text, re.M)))
    if tm_files != expected_in_menu:
        errors.append(f"TOOL_MENU.lsp の登録LSPが実ファイルと不一致: menu={tm_files} / actual={expected_in_menu}")

    readme_text = open(os.path.join(ROOT_DIR, "README.md"), encoding="utf-8").read()
    readme_files = sorted(set(re.findall(r"`([A-Za-z0-9_-]+\.lsp)`", readme_text)))
    if readme_files != actual_lsps:
        errors.append(f"README.md の記載LSPが実ファイルと不一致: readme={readme_files} / actual={actual_lsps}")

    site_js = open(os.path.join(ROOT_DIR, "site.js"), encoding="utf-8").read()
    site_lsps = sorted(set(re.findall(r'"([A-Za-z0-9_-]+\.lsp)"', site_js)))
    if site_lsps != actual_lsps:
        errors.append(f"site.js の記載LSPが実ファイルと不一致: site={site_lsps} / actual={actual_lsps}")

    for manual_rel in re.findall(r'manual:\s*"([^"]+)"', site_js):
        target = os.path.normpath(os.path.join(ROOT_DIR, manual_rel))
        if not os.path.isfile(target):
            errors.append(f"site.js の参照マニュアルが存在しません: {manual_rel}")

    for files_block in re.findall(r"files:\s*\[([^\]]+)\]", site_js):
        for fname in re.findall(r'"([^"]+)"', files_block):
            if not os.path.isfile(os.path.join(ROOT_DIR, fname)):
                errors.append(f"site.js の参照ファイルが存在しません: {fname}")

    tool_count = len(re.findall(r'\bid:\s*"[^"]+"', site_js))
    index_html = open(os.path.join(ROOT_DIR, "index.html"), encoding="utf-8").read()
    if f"全{tool_count}ツール収録" not in index_html or f"全{tool_count}件" not in index_html:
        errors.append(f"index.html のツール件数表記が site.js ({tool_count}件) と不一致です")

    return errors


def check_personal_paths():
    findings = []
    targets = get_dist_files() + [
        os.path.join(ROOT_DIR, name)
        for name in ("GEMINI.md", "index.html", "site.css", "site.js")
        if os.path.isfile(os.path.join(ROOT_DIR, name))
    ]
    for path in sorted(set(targets)):
        rel = os.path.relpath(path, ROOT_DIR)
        raw = open(path, "rb").read()
        try:
            text = raw.decode("utf-8")
        except UnicodeDecodeError:
            text = raw.decode("cp932", errors="replace")
        for line_no, line in enumerate(text.splitlines(), 1):
            for pat in PERSONAL_PATH_PATTERNS:
                if pat.search(line):
                    findings.append(f"{rel}:{line_no}: 個人PC固有パス検出 -> {line.strip()[:80]}")
                    break
    return findings


def build_zip():
    dist_files = get_dist_files()
    with zipfile.ZipFile(ZIP_PATH, "w", compression=zipfile.ZIP_DEFLATED) as zf:
        for path in dist_files:
            rel = os.path.relpath(path, ROOT_DIR).replace(os.sep, "/")
            zf.write(path, arcname=f"AutoLISP/{rel}")
    return len(dist_files), os.path.getsize(ZIP_PATH)


def check_zip():
    errors = []
    if not os.path.isfile(ZIP_PATH):
        return ["AutoLISP-tools.zip が存在しません（--build-zip で生成してください）"]

    expected = {}
    for path in get_dist_files():
        rel = os.path.relpath(path, ROOT_DIR).replace(os.sep, "/")
        expected[f"AutoLISP/{rel}"] = open(path, "rb").read()

    with zipfile.ZipFile(ZIP_PATH, "r") as zf:
        bad = zf.testzip()
        if bad is not None:
            errors.append(f"AutoLISP-tools.zip 破損エントリ: {bad}")
            return errors
        actual_names = sorted(zf.namelist())
        expected_names = sorted(expected.keys())
        if actual_names != expected_names:
            missing = sorted(set(expected_names) - set(actual_names))
            extra = sorted(set(actual_names) - set(expected_names))
            errors.append(f"AutoLISP-tools.zip 収録ファイル不一致 (不足={missing}, 余剰={extra})")
            return errors
        for arcname, disk_bytes in expected.items():
            if zf.read(arcname) != disk_bytes:
                errors.append(f"AutoLISP-tools.zip の中身が最新ファイルと不一致: {arcname}")
    return errors


def check_js_syntax():
    if shutil.which("node") is None:
        return []
    res = subprocess.run(
        ["node", "--check", os.path.join(ROOT_DIR, "site.js")],
        capture_output=True,
        text=True,
    )
    if res.returncode != 0:
        return [f"site.js 構文エラー: {res.stderr.strip()}"]
    return []


def tokenize_lisp(text):
    tokens = []
    i = 0
    n = len(text)
    line_no = 1
    while i < n:
        c = text[i]
        nxt = text[i + 1] if i + 1 < n else ""
        if c == "\n":
            line_no += 1
            i += 1
            continue
        if c in " \t\r":
            i += 1
            continue
        if c == ";" and nxt == "|":
            i += 2
            while i < n - 1 and not (text[i] == "|" and text[i + 1] == ";"):
                if text[i] == "\n":
                    line_no += 1
                i += 1
            i += 2
            continue
        if c == ";":
            while i < n and text[i] != "\n":
                i += 1
            continue
        if c == '"':
            start_line = line_no
            i += 1
            while i < n:
                if text[i] == "\\":
                    if i + 1 < n and text[i + 1] == "\n":
                        line_no += 1
                    i += 2
                    continue
                if text[i] == "\n":
                    line_no += 1
                if text[i] == '"':
                    i += 1
                    break
                i += 1
            tokens.append(("STR", '""', start_line))
            continue
        if c in "()'":
            tokens.append((c, c, line_no))
            i += 1
            continue
        start = i
        while i < n and text[i] not in " \t\r\n()\";":
            i += 1
        tokens.append(("SYM", text[start:i], line_no))
    return tokens


def check_vl_catch_all_apply_arity(text, filename):
    """全 (vl-catch-all-apply fn args) 呼び出しが正確に2引数であることを検証（H1再発防止）."""
    errors = []
    tokens = tokenize_lisp(text)
    idx = 0
    total = len(tokens)
    while idx < total - 1:
        if tokens[idx][0] == "(" and tokens[idx + 1][0] == "SYM" and tokens[idx + 1][1].lower() == "vl-catch-all-apply":
            call_line = tokens[idx + 1][2]
            arg_count = 0
            j = idx + 2
            depth = 1
            while j < total and depth > 0:
                ttype = tokens[j][0]
                if ttype == ")":
                    depth -= 1
                    j += 1
                    break
                if depth == 1:
                    arg_count += 1
                    # 1引数を読み飛ばす（クォート付き式も1引数として扱う）
                    while j < total and tokens[j][0] == "'":
                        j += 1
                    if j < total and tokens[j][0] == "(":
                        sub_depth = 1
                        j += 1
                        while j < total and sub_depth > 0:
                            if tokens[j][0] == "(":
                                sub_depth += 1
                            elif tokens[j][0] == ")":
                                sub_depth -= 1
                            j += 1
                    else:
                        j += 1
                else:
                    j += 1
            if arg_count != 2:
                errors.append(
                    f"{filename}:{call_line}: vl-catch-all-apply の引数が {arg_count} 個です（必ず2引数: 関数と引数リストが必要）"
                )
        idx += 1
    return errors


def check_regression_guards():
    """bug-audit で修正した不具合の再発防止チェック."""
    errors = []
    lsp_texts = {}
    for path in sorted(glob.glob(os.path.join(ROOT_DIR, "*.lsp"))):
        name = os.path.basename(path)
        text = open(path, "rb").read().decode("cp932")
        lsp_texts[name] = text
        errors.extend(check_vl_catch_all_apply_arity(text, name))
        if "(grread" in text.lower() and "(listp " not in text.lower():
            errors.append(f"{name}: grread 戻り値の listp ガードが不足しています")

    if "TOOL_MENU.lsp" in lsp_texts:
        tm = lsp_texts["TOOL_MENU.lsp"]
        if "(= ps_exit 0)" not in tm:
            errors.append("TOOL_MENU.lsp: PowerShell終了コード0判定が抜けています（DCLフォールバック不全リスク）")

    if "CONT-OFFSET.lsp" in lsp_texts:
        co = lsp_texts["CONT-OFFSET.lsp"]
        if '(initget "Exit _Exit")' in co:
            errors.append("CONT-OFFSET.lsp: COFFループの initget に 6（0・負数禁止）が抜けています")

    for ucs_file in ("ROUTE.lsp", "SCLFIX.lsp", "TURN.lsp", "PLCSV.lsp", "PLPT.lsp", "PointZoom.lsp", "TRACK.lsp"):
        if ucs_file in lsp_texts and "(trans " not in lsp_texts[ucs_file]:
            errors.append(f"{ucs_file}: UCS/OCS座標変換 (trans ...) が見つかりません")

    site_js = open(os.path.join(ROOT_DIR, "site.js"), encoding="utf-8").read()
    if "activeRequestId" not in site_js:
        errors.append("site.js: マニュアル非同期取得のレースコンディション防止ガードがありません")

    return errors


def main():
    parser = argparse.ArgumentParser(description="AutoLISP 検証・配布ZIP生成ツール")
    parser.add_argument("--build-zip", action="store_true", help="AutoLISP-tools.zip を最新ファイルから再生成する")
    parser.add_argument("--skip-zip", action="store_true", help="ZIP整合性チェックをスキップする（作業途中チェック用）")
    args = parser.parse_args()

    if args.build_zip:
        count, size = build_zip()
        print(f"[BUILD] AutoLISP-tools.zip を再生成しました ({count}ファイル / {size:,} bytes)")

    errors = []
    errors.extend(check_encodings_and_lisp())
    errors.extend(check_catalog_sync())
    if not args.skip_zip:
        errors.extend(check_zip())
    errors.extend(check_js_syntax())
    errors.extend(check_personal_paths())
    errors.extend(check_regression_guards())

    if errors:
        print("[FAIL] 検証エラーが見つかりました:")
        for err in errors:
            print(f"  - {err}")
        return 1

    print("[PASS] 文字コード・LISP括弧・カタログ同期・JS構文・ZIP整合性の全検証に合格しました。")
    return 0


if __name__ == "__main__":
    sys.exit(main())
