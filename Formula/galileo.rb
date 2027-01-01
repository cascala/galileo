class Galileo < Formula
  desc "Computer algebra system with exact symbolic math, numerics and plots"
  homepage "https://cascala.github.io/igalileo/"
  url "https://github.com/cascala/galileo/archive/refs/tags/0.7.12.tar.gz"
  sha256 "4a87c7bfd43c5390c38b3076c79924675dd8a10b79148d88592c2c90abad1207"
  license "Apache-2.0"
  head "https://github.com/cascala/galileo.git", branch: "master"

  depends_on "rust" => :build

  def install
    system "cargo", "install", *std_cargo_args
  end

  test do
    (testpath/"test.gg").write <<~EOS
      deriv(x^3, x)
      1/3 + 2/6
      factor(x^2 - 1)
    EOS
    output = shell_output("#{bin}/galileo test.gg")
    assert_match "3*x^2", output
    assert_match "2/3", output
    assert_match "(x-1)*(x+1)", output.delete(" ")
    assert_match version.to_s, shell_output("#{bin}/galileo --version")
  end
end
