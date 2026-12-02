#!/bin/bash

set -xe

echo "================== node lsps =================="

bun add -g @prisma/language-server &&
bun add -g pyright &&
bun add -g typescript-language-server &&
bun add -g intelephense &&
bun add -g livedown &&
bun add -g perlnavigator-server

echo "================== cargo lsps =================="

cargo install slint-lsp

echo "================== other stuff =================="

pip install pygments 
