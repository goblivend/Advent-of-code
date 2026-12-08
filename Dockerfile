FROM haskell:9.10.3-slim-bookworm

# Install best text editor
RUN apt-get update && apt-get install -y vim z3

RUN cabal update

WORKDIR /home/aoc

# Copy base project to force cabal to install dependencies in the image
COPY ./AdventOfCode.cabal /home/aoc/AdventOfCode.cabal

# Installing the profiling dependencies
RUN cabal build --only-dependencies --enable-profiling

RUN echo '#!/bin/sh\n ./dist-newstyle/build/x86_64-linux/ghc-9.10.3/AdventOfCode-0.1.0.0/x/AdventOfCode/build/AdventOfCode/AdventOfCode +RTS -p -RTS $@' > profile && chmod u+x profile
RUN echo '#!/bin/sh\n ./dist-newstyle/build/x86_64-linux/ghc-9.10.3/AdventOfCode-0.1.0.0/x/AdventOfCode/build/AdventOfCode/AdventOfCode $@' > run && chmod u+x run

CMD ["bash"]
