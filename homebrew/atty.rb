# This formula belongs in the tap bretfh/homebrew-automatty, at Formula/atty.rb.
# The version and the sha256 lines track a tagged release: copy them from the
# release's SHA256SUMS.
class Atty < Formula
  desc "Terminal emulator and multiplexer that knows what the program in each pane is doing"
  homepage "https://github.com/bretfh/automatty"
  version "0.1.9"
  revision 1
  license "GPL-3.0-or-later"

  on_macos do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-arm64.tar.gz"
      sha256 "971c7b57853aaed6b02064951c97d10c4570e7489524e087ab13beff32992be8"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-x86_64.tar.gz"
      sha256 "c23d7ec63f9a64befdbaf4b9d7a1776cc1d22d55763425001bf17d534bc2e388"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-aarch64.tar.gz"
      sha256 "595929f2b4aa57eaf2286d5dc482a6b0493ef7c9b0da469d33dfb3c574de6ab3"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-x86_64.tar.gz"
      sha256 "da7aaa657c0ba53cdd140addad58d304059a8f420e820ce035a50306765cfb90"
    end
  end

  def install
    bin.install "atty"
  end

  test do
    assert_match "atty v#{version}", shell_output("#{bin}/atty version")
  end
end
