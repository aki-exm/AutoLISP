tool_menu_dialog : dialog {
    label = "AutoLISP ツール案内・実行メニュー";
    spacer;

    : column {
        : text {
            label = "使いたいツールを選択して「実行」を押すか、ダブルクリックしてください:";
        }

        : list_box {
            key = "tool_list";
            width = 68;
            height = 12;
            allow_accept = true;
        }

        : boxed_column {
            label = "選択したツールの詳細";
            : text {
                key = "tool_cmd";
                width = 65;
            }
            : text {
                key = "tool_desc1";
                width = 65;
            }
            : text {
                key = "tool_desc2";
                width = 65;
            }
        }
    }

    spacer;

    : row {
        fixed_width = true;
        alignment = centered;
        : button {
            label = "実 行 (Run)";
            key = "run_btn";
            is_default = true;
            width = 14;
        }
        : button {
            label = "閉じる (Close)";
            key = "cancel";
            is_cancel = true;
            width = 14;
        }
    }
}