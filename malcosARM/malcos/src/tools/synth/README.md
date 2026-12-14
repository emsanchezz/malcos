### Install Racket/Rosette
Download Racket (version 8.1 or later) for your given platform from [here](https://racket-lang.org/download/).

This install should include the `raco` package manager, which we use to install Rosette:
```bash
raco pkg install rosette
```

### Configure

Add the following to the `config.env.sh` file, replacing `/path/to/{HOLBA_RACKET_DIR}` with the actual path where Racket is installed on your system:
```bash
export HOLBA_RACKET_DIR=/path/to/{HOLBA_RACKET_DIR}
```
Example:
```bash
export HOLBA_RACKET_DIR=/usr/racket
```
