#!/bin/bash

if [ -z "$1" ]; then
  echo "Usage: $0 <input_file>"
  exit 1
fi

if [ -z "$2" ]; then
  aarch64-linux-gnu-gcc -o EXEName -z noexecstack -march=armv8-a "$1"
  qemu-aarch64 -L /usr/aarch64-linux-gnu/ EXEName
else
  riscv64-unknown-elf-as "$1" -o "$1".o
  riscv64-unknown-elf-gcc "$1".o -o "$1".elf # link the C standard library
  spike pk "$1".elf
fi