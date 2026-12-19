# This formula belongs in the tap bretfh/homebrew-automatty, at Formula/atty.rb.
# The version and the sha256 lines track a tagged release: copy them from the
# release's SHA256SUMS.
class Atty < Formula
  desc "Terminal emulator and multiplexer that knows what the program in each pane is doing"
  homepage "https://github.com/bretfh/automatty"
  version "0.1.7"
  license "GPL-3.0-or-later"

  on_macos do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-arm64.tar.gz"
      sha256 "68770c23f6dbacf16e0cfdd9eb345482f67cac04e92e81d2cc2e159282c54b61"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-x86_64.tar.gz"
      sha256 "cf3c4fb57aed5bc9a7754f428b5785d5cff0362ca44f4f7193929b5d475f3a48"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-aarch64.tar.gz"
      sha256 "8439b6ae4b57437db11d3f9f51348712d34205d42044808d2e6712013260eebd"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-x86_64.tar.gz"
      sha256 "2354effc7b8f0f2ab3f4bf1da3fae52267e327f9351b324a4044ed51d42b91aa"
    end
  end

  def install
    bin.install "atty"
  end

  test do
    assert_match "atty v#{version}", shell_output("#{bin}/atty version")
  end
end
