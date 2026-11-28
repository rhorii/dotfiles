{ config, lib, ... }:
{
  # home.file では Nix ストアへのシンボリックリンクが作られ Karabiner-Elements が書き込めない。
  # activation でコピーすることで書き込み可能にする。
  home.activation.karabinerJson = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    _dir="$HOME/.config/karabiner"
    _dest="$_dir/karabiner.json"

    $DRY_RUN_CMD mkdir -p "$_dir"

    # 既存のシンボリックリンクを削除
    if [ -L "$_dest" ]; then
      $DRY_RUN_CMD rm "$_dest"
    fi

    # Nix ストアからコピー（書き込み可能）
    $DRY_RUN_CMD cp "${./karabiner.json}" "$_dest"
    $DRY_RUN_CMD chmod 644 "$_dest"
  '';
}
