#!/bin/bash

cd -- "$(dirname -- "${BASH_SOURCE[0]}")" || exit 1

pushd vue
npm install
npm update
npm run build
popd

mkdir -p tmp
chmod a+w tmp
