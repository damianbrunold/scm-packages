#!/bin/bash
set -e
cd "$(dirname "$0")"
rsync -avz site/packages/ dabr.ch:www/scm-packages/packages/
rsync -avz site/index dabr.ch:www/scm-packages/index
rsync -avz --delete site/docs/ dabr.ch:www/scm-packages/docs/
rsync -avz site/index.html dabr.ch:www/scm-packages/index.html

rsync -avz site/ safe:www/scm-packages/
