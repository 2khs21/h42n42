FROM ocaml/opam:debian-13-ocaml-5.3

ENV OPAMYES=1
ENV OPAMCONFIRMLEVEL=unsafe-yes

USER root
# Debian 13 ships Binaryen >= 119. Eliom 12 needs wasm-opt/wasm-merge from it.
RUN apt-get update && apt-get install -y --no-install-recommends \
    binaryen \
    libgdbm-dev \
    libev-dev \
    pkg-config \
    libgmp-dev \
    libpcre2-dev \
    libssl-dev \
    zlib1g-dev \
    m4 \
    && rm -rf /var/lib/apt/lists/* \
    && wasm-opt --version

USER opam
WORKDIR /home/opam/h42n42

RUN opam install --assume-depexts -y eliom ocsipersist-dbm
RUN opam install --assume-depexts -y ocsipersist-dbm-config

COPY --chown=opam:opam . .

# Makefile comes from eliom-distillery; skip compile until it exists.
RUN bash -lc "eval \$(opam env) && if [ -f Makefile ]; then make all; fi"

EXPOSE 8080

CMD ["bash", "-lc", "eval $(opam env) && if [ -f Makefile ]; then make test.byte; else bash; fi"]