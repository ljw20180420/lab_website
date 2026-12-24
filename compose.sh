#!/bin/bash

cd -- "$(dirname -- "${BASH_SOURCE[0]}")" || exit 1

# This is the start script for docker compose.

# nginx/setup.sh
# jekyll/setup.sh
# shiny-server/setup.R
# rearr/setup.sh

# Stop and remove previous up
docker compose down
# Pull remote images
docker compose pull
# Up in the background
docker compose up
