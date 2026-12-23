#!/bin/bash

cd -- "$(dirname -- "${BASH_SOURCE[0]}")" || exit 1

bundle update --bundler
bundle update --all
bundle exec jekyll build
