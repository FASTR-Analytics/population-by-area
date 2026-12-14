#!/bin/bash
# Publish Population by area to its Hugging Face Space.
# Usage: ./deploy_to_hf.sh
#
# Sends the committed main branch to the Space (git remote "huggingface").
# Only committed files are published: commit, and push to GitHub, first.

set -e
cd "$(dirname "$0")"

if [ "$(git branch --show-current)" != "main" ]; then
  echo "You are not on main. Switch to main first: git checkout main"
  exit 1
fi
if ! git diff --quiet || ! git diff --cached --quiet; then
  echo "You have uncommitted changes to tracked files. Commit them first."
  exit 1
fi

echo "Publishing main ($(git rev-parse --short HEAD)) to Hugging Face..."
git push huggingface main
echo "Published. The Space rebuilds in a few minutes."
echo "App:        https://huggingface.co/spaces/CIJBoulange/population-by-area"
echo "Build logs: https://huggingface.co/spaces/CIJBoulange/population-by-area?logs=build"
