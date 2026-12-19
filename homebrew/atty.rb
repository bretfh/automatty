# This formula belongs in the tap bretfh/homebrew-automatty, at Formula/atty.rb.
# The version and the sha256 lines track a tagged release: copy them from the
# release's SHA256SUMS.
class Atty < Formula
  desc "Terminal emulator and multiplexer that knows what the program in each pane is doing"
  homepage "https://github.com/bretfh/automatty"
  version "0.1.8"
  license "GPL-3.0-or-later"

  on_macos do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-arm64.tar.gz"
      sha256 "db325206f69702f03f3a93386aa0cdbef503af79fa1aefd87c9275533fc21b24"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-darwin-x86_64.tar.gz"
      sha256 "50379087b6590dc97241a5f86c2c4891d6b52b600910b90440f69ef401d467a2"
    end
  end

  on_linux do
    on_arm do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-aarch64.tar.gz"
      sha256 "624046d9dd2c67cb4f0fa3c25eba6499a88335e034e656fa0c5fc815fed35af4"
    end
    on_intel do
      url "https://github.com/bretfh/automatty/releases/download/v#{version}/atty-v#{version}-linux-x86_64.tar.gz"
      sha256 "f6f9a9fff7dd3b4d6ec9ef54e2a09e602514ab818809b6505bdd95d433dd61b2"
    end
  end

  def install
    bin.install "atty"
  end

  test do
    assert_match "atty v#{version}", shell_output("#{bin}/atty version")
  end
end
