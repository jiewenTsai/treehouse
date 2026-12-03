#!/usr/bin/env bash
# treehouse：macOS、Ubuntu 一鍵安裝
#
# 打開「終端機」（macOS：按 Command+空白鍵，輸入 Terminal；Ubuntu：按 Ctrl+Alt+T），
# 貼上這一行，按 Enter：
#
#   macOS：  curl -fsSL https://raw.githubusercontent.com/jiewenTsai/treehouse/main/unix/install.sh | bash
#   Ubuntu： wget -qO- https://raw.githubusercontent.com/jiewenTsai/treehouse/main/unix/install.sh | bash
#
# 要裝 main 分支（每次推送就更新，不等發布）：在 bash 前面加 TREEHOUSE_CHANNEL=main，例如
#   curl -fsSL https://raw.githubusercontent.com/jiewenTsai/treehouse/main/unix/install.sh | TREEHOUSE_CHANNEL=main bash
#
# 它做的事：
# 1. 找電腦上的 R；沒有、比 CRAN 的前一版還舊，或是 macOS 上 Homebrew 的 R（套件都要編譯），
#    就裝最新版：macOS 用 CRAN 的官方安裝檔，Ubuntu 用 CRAN 的 apt 套件庫。
#    這一步會問一次電腦的密碼（輸入時畫面不會顯示）；
# 2. 用這個 R 執行 treehouse 的 install.R：裝 treehouse 與它需要的套件、在桌面建兩個捷徑
#    （treehouse、treehouse 更新）、檢查這台電腦（Claude Code、Quarto、mentor skills）。
#
# 再跑一次沒有關係：R 夠新就不會重裝，treehouse 夠新就不會重抓。
#
# 環境變數（測試用）：
#   TREEHOUSE_CHANNEL=main|release   裝哪個版本（預設 release；選過會記住）
#   TREEHOUSE_INSTALL_R=1            不管有沒有 R，都安裝最新版
#   TREEHOUSE_INSTALL_URL=…          install.R 的位置（網址或本機路徑）

# 整個腳本包在函式裡：用 curl … | bash 時，下載不完整的腳本不會只執行一半
main() {
  set -u
  local cran='https://cloud.r-project.org'
  local install_r_url="${TREEHOUSE_INSTALL_URL:-https://raw.githubusercontent.com/jiewenTsai/treehouse/main/install.R}"
  local os
  os="$(uname -s)"

  say() { printf '%b\n' "$1"; }
  green() { say "\033[32m$1\033[0m"; }
  yellow() { say "\033[33m$1\033[0m"; }
  cyan() { say "\033[36m$1\033[0m"; }
  fail() {
    say ''
    say "\033[31m✖ $1\033[0m"
    say "\033[31m  請把這個視窗的畫面截圖，到 https://github.com/jiewenTsai/treehouse/issues 回報。\033[0m"
    exit 1
  }
  fetch() {
    if command -v curl >/dev/null 2>&1; then curl -fsSL "$@"
    else wget -qO- "$@"; fi
  }
  fetch_to() {
    if command -v curl >/dev/null 2>&1; then curl -fsSL "$1" -o "$2"
    else wget -qO "$2" "$1"; fi
  }
  as_root() {
    if [ "$(id -u)" -eq 0 ]; then "$@"; else sudo "$@"; fi
  }

  find_rscript() {
    local c
    for c in /Library/Frameworks/R.framework/Resources/bin/Rscript \
             "$(command -v Rscript 2>/dev/null)" \
             /usr/local/bin/Rscript /usr/bin/Rscript /opt/R/current/bin/Rscript; do
      if [ -n "$c" ] && [ -x "$c" ]; then echo "$c"; return 0; fi
    done
    return 1
  }

  # 最舊可以用的 R：CRAN 的前一版（Old-release）的 x.y；連不上 CRAN 時用 4.2
  minimum_r() {
    local v
    v="$(fetch "$cran/src/base/VERSION-INFO.dcf" 2>/dev/null |
         sed -n 's/^Old-release:[[:space:]]*\([0-9]*\.[0-9]*\).*/\1/p')"
    if [ -n "$v" ]; then echo "$v.0"; else echo '4.2.0'; fi
  }

  r_version() { "$1" -e 'cat(as.character(getRversion()))' 2>/dev/null; }
  r_source_only() {
    [ "$os" = 'Darwin' ] && [ "$("$1" -e 'cat(.Platform$pkgType)' 2>/dev/null)" = 'source' ]
  }
  r_new_enough() {
    [ "$("$1" -e "cat(getRversion() >= '$2' && getRversion() >= '4.2.0')" 2>/dev/null)" = 'TRUE' ]
  }

  install_r_mac() {
    local arch pkg file
    arch="$(uname -m)"
    if [ "$arch" = 'arm64' ]; then pkg='arm64'; else pkg='x86_64'; fi
    file="$(fetch "$cran/bin/macosx/" |
            grep -o "href=\"[^\"]*R-[0-9.]*-$pkg\.pkg\"" | head -n 1 | sed 's/^href="//; s/"$//')"
    [ -n "$file" ] || fail '在 CRAN 找不到 macOS 的 R 安裝檔'
    cyan "== 安裝 R（約 2-5 分鐘；請輸入這台電腦的密碼，輸入時畫面不會顯示）"
    say "   下載 $(basename "$file")"
    fetch_to "$cran/bin/macosx/$file" "/tmp/$(basename "$file")" || fail '下載 R 的安裝檔失敗'
    say '   安裝中…'
    as_root installer -pkg "/tmp/$(basename "$file")" -target / || fail 'R 的安裝程式沒有完成'
    rm -f "/tmp/$(basename "$file")"
  }

  install_r_ubuntu() {
    local codename id
    id="$(. /etc/os-release && echo "${ID:-}")"
    codename="$(. /etc/os-release && echo "${VERSION_CODENAME:-${UBUNTU_CODENAME:-}}")"
    cyan "== 安裝 R（約 2-5 分鐘；請輸入這台電腦的密碼，輸入時畫面不會顯示）"
    export DEBIAN_FRONTEND=noninteractive
    as_root apt-get update -qq || fail 'apt-get update 失敗（檢查網路）'
    as_root apt-get install -y -qq --no-install-recommends ca-certificates curl gnupg lsb-release >/dev/null ||
      fail '安裝 curl、gnupg 失敗'
    if [ "$id" = 'ubuntu' ] && [ -n "$codename" ]; then
      curl -fsSL "$cran/bin/linux/ubuntu/marutter_pubkey.asc" |
        as_root tee /etc/apt/trusted.gpg.d/cran_ubuntu_key.asc >/dev/null || fail '下載 CRAN 的金鑰失敗'
      echo "deb $cran/bin/linux/ubuntu $codename-cran40/" |
        as_root tee /etc/apt/sources.list.d/cran-r.list >/dev/null
      as_root apt-get update -qq || fail 'apt-get update 失敗（CRAN 的套件庫）'
    fi
    as_root apt-get install -y -qq --no-install-recommends r-base r-base-dev \
      libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev libfreetype6-dev \
      libharfbuzz-dev libfribidi-dev libpng-dev libjpeg-dev libtiff-dev libuv1-dev xdg-utils >/dev/null ||
      fail '用 apt 安裝 R 失敗'
  }

  say ''
  cyan '=== treehouse：安裝 ==='

  case "$os" in
    Darwin) ;;
    Linux) [ -f /etc/os-release ] || fail '這個安裝程式支援 Ubuntu（與 Debian）；其他 Linux 請先自己裝 R，再在 R 裡執行 install.R' ;;
    *) fail "不支援的系統：$os（Windows 請用 windows/install.ps1）" ;;
  esac

  local minimum rscript
  minimum="$(minimum_r)"
  rscript="$(find_rscript || true)"
  if [ -n "$rscript" ] && [ -z "${TREEHOUSE_INSTALL_R:-}" ] && r_new_enough "$rscript" "$minimum" &&
     ! r_source_only "$rscript"; then
    green "✔ 已經有 R $(r_version "$rscript")：$rscript"
  else
    if [ -n "$rscript" ] && [ -z "${TREEHOUSE_INSTALL_R:-}" ] && r_source_only "$rscript"; then
      yellow "  這台電腦的 R 是 Homebrew 裝的（$rscript）：它沒有編好的套件，每個套件都要編譯。"
      yellow '  現在另外裝 CRAN 的 R（Homebrew 的 R 不會動），桌面捷徑會用 CRAN 的 R。'
    elif [ -n "$rscript" ] && [ -z "${TREEHOUSE_INSTALL_R:-}" ]; then
      yellow "  這台電腦的 R（$(r_version "$rscript")）太舊了：需要 $minimum 以上，現在幫你裝新版。"
    elif [ -z "$rscript" ]; then
      yellow '  這台電腦還沒有 R，現在幫你裝。'
    fi
    if [ "$os" = 'Darwin' ]; then install_r_mac; else install_r_ubuntu; fi
    rscript="$(find_rscript || true)"
    if [ -z "$rscript" ] || ! r_new_enough "$rscript" "$minimum" || r_source_only "$rscript"; then
      fail 'R 裝好了，但找不到可以用的 Rscript'
    fi
    green "✔ R $(r_version "$rscript") 已安裝：$rscript"
  fi

  say ''
  cyan '== 安裝 treehouse（第一次約 2-5 分鐘，請不要關掉這個視窗）'
  "$rscript" -e "source('$install_r_url')" </dev/null || fail '安裝時出了問題（看上面的紅字）'

  say ''
  green '=== 完成 ==='
  yellow '上面的檢查表：R 和 treehouse 打勾就能開；有 ✖ 的照它寫的做。'
  green '桌面上有兩個捷徑：「treehouse」雙擊就開；「treehouse 更新」雙擊就更新到最新版。'
  green '使用時會有一個終端機視窗，treehouse 開著時不要關它；關掉這個視窗就會關閉 treehouse。'
  if [ "$os" = 'Linux' ]; then
    yellow 'Ubuntu 的桌面捷徑第一次要按右鍵，選「允許啟動」（Allow Launching）。'
  fi
}

main "$@"
