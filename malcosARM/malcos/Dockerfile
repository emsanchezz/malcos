FROM ubuntu:22.04 AS source
RUN apt-get update && \
    DEBIAN_FRONTEND=noninteractive \
    apt-get install -y git
RUN git clone https://github.com/emsanchezz/malcos.git /malcos



FROM ubuntu:22.04

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y \
    git \
    build-essential \
    libtinfo5 \
    python3 \
    python3-pip \
    unzip \
    wget \
    make && \
    apt-get  clean && \
    rm -rf /var/lib/apt/lists/*


# HolBA dependencies
ENV HOLBA_OPT_DIR=/opt/HolBA_opt
WORKDIR /opt/HolBA-synth

COPY --from=source /malcos/malcosARM/malcos/scripts /opt/HolBA-synth/scripts
COPY --from=source /malcos/malcosARM/malcos/README.md ./

#RUN sed -i '/echo "Do you want to clone with public key authentication?"/,$d' ./scripts/setup/install_embexp_opt.sh && \
#    sed -i '/echo "Do you want to clone with public key authentication?"/,$d' ./scripts/setup/install_embexp_logs.sh

RUN printf '2\n2\n' | ./scripts/setup/install_all.sh


# Racket and Rosette
RUN wget https://download.racket-lang.org/installers/8.11.1/racket-8.11.1-x86_64-linux-cs.sh -O /tmp/racket.sh && \
    chmod +x /tmp/racket.sh && \
    /tmp/racket.sh --dest /opt/racket && \
    rm /tmp/racket.sh
RUN /opt/racket/bin/raco pkg install --auto --no-docs rosette
ENV HOLBA_RACKET_DIR=/opt/racket


# BIR-angr
# install BIR-angr with git or ensure you have it copied locally
ARG BIR_ANGR_COMMIT=bc6137b48927600b0016952cabc6586988d0c03f
RUN git clone --single-branch --branch conc_exec \
     https://github.com/kth-step/BIR-angr.git ./src/tools/angr/python && \
    git -C ./src/tools/angr/python checkout -q ${BIR_ANGR_COMMIT}
# install BIR-angr requirements
RUN pip3 install --no-cache-dir -r ./src/tools/angr/python/requirements.txt
ENV HOLBA_ANGR_USE_PYTHONDIR=1


# Other dependencies
COPY --from=source /malcos/malcosARM/malcos/src/tools/scamv/examples/malcos-scripts/requirements.txt ./src/tools/scamv/examples/malcos-scripts/requirements.txt
RUN pip3 install --no-cache-dir -r ./src/tools/scamv/examples/malcos-scripts/requirements.txt


# HolBA
COPY --from=source /malcos/malcosARM/malcos /opt/HolBA-synth

SHELL ["/bin/bash", "-c"]
RUN ./configure.sh
RUN source env.sh && make main


# Entry
WORKDIR /opt/HolBA-synth/src/tools/scamv/examples
ENTRYPOINT ["/bin/bash", "-c", "source /opt/HolBA-synth/env.sh && exec bash"]

