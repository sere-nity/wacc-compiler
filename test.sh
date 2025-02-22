#!/bin/bash

if [ -z "$1" ]; then
  echo "Usage: $0 <input_file>"
  exit 1
fi

aarch64-linux-gnu-gcc -o EXEName -z noexecstack -march=armv8-a "$1"
qemu-aarch64 -L /usr/aarch64-linux-gnu/ EXEName