# This formula belongs in the tap bretfh/homebrew-automatty, at Formula/atty.rb.
# The version and the sha256 lines track a tagged release: copy them from the
# release's SHA256SUMS.
class Atty < Formula
  desc "Terminal emulator and multiplexer that knows what the program in each pane is doing"
  homepage "https://github.com/bretfh/automatty"
  version "0.3.0"
  license "GPL-3.0-or-later"

  on_macos do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-arm64.tar.gz"
      sha256 "a83b85d7f5191ddd00313a18e6375c3056950d1d749057b1e4b20c47e52eff25"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-x86_64.tar.gz"
      sha256 "5db8b0b441efaea40144ae26ef9539edda65bc059ed62c3c5144819983904910"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-aarch64.tar.gz"
      sha256 "4df7e32fc96ce5ca1eb620981d3c6cef11369936d9fa4f924e937fe0019fc1c5"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-x86_64.tar.gz"
      sha256 "da1947789a0901c2d3867feac2d827dd499ea25104d8443082d42add2520fbb7"
    end
  end

  def install
    bin.install "atty"
    bin.install "automatty-desktop" if File.exist?("automatty-desktop")
  end

  test do
    assert_match "atty v#{version}", shell_output("#{bin}/atty version")
  end
end
