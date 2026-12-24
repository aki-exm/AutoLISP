stair_dialog : dialog {
    label = "階段設定 [メートル単位]";
    spacer;

    : column {
        : boxed_column {
            label = "寸法設定";

            : edit_box {
                label = "蹴上げ (Rise) [m]";
                key = "rise";
                edit_width = 10;
            }

            : edit_box {
                label = "踏面 (Tread) [m]";
                key = "tread";
                edit_width = 10;
            }

            : edit_box {
                label = "段数 (Number)";
                key = "num";
                edit_width = 10;
            }
        }

        : boxed_radio_column {
            label = "作図方向";
            key = "dir_mode";

            : radio_button {
                label = "画面指示（マウスで方向を決定）";
                key = "dir_mouse";
            }
            : radio_button {
                label = "右向き（右上がり／右下り）";
                key = "dir_right";
            }
            : radio_button {
                label = "左向き（左上がり／左下り）";
                key = "dir_left";
            }
        }

        : boxed_column {
            label = "オプション";

            : toggle {
                label = "下り階段";
                key = "down";
            }

            : toggle {
                label = "5段毎に段数表示";
                key = "five";
            }
        }
    }

    spacer;

    ok_cancel;
}