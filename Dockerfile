# ZeroBounce Pascal SDK – unit tests (FPC + FPCUnit console runner)
# Same Ubuntu release as the ubuntu-latest CI runner (ubuntu-26.04).
FROM ubuntu:26.04@sha256:a8417def3fc37c2d8cf513fe69ef871d415a45a27847779fae461c5047710edd

RUN apt-get update && apt-get install -y --no-install-recommends \
    fpc \
    fp-units-fcl \
    fp-units-base \
    libssl-dev \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

COPY . .

# Build console test runner (no LCL/GUI). Unit path: src + tests; fpcunit from fp-units-fcl
RUN fpc -Fu./src -Fu./tests -Mobjfpc -O2 -gl -viwn \
    tests/unit_tests_console.lpr -FE.

# Run all registered tests (--all); exit code 1 on failure

USER 65532:65532

CMD ["./unit_tests_console", "--all"]
