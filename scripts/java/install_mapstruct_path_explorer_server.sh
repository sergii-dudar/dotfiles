#!/usr/bin/env bash
set -euo pipefail

ms_path_explorer_jar_name="mapstruct-path-explorer.jar"
ms_path_explorer_dir="$HOME/tools/java-extensions/mapstruct"
ms_path_explorer_repo="$ms_path_explorer_dir/mapstruct-path-explorer-repo"
if [ -d "$ms_path_explorer_repo/.git" ]; then
    echo "$ms_path_explorer_repo already exists, updating..."
    git -C "$ms_path_explorer_repo" pull
else
    mkdir -p "$ms_path_explorer_dir"
    git clone https://github.com/sergii-dudar/mapstruct-path-explorer.git "$ms_path_explorer_repo"
fi

cd "$ms_path_explorer_repo"
./mvnw clean package -U -DskipTests
cp "target/$ms_path_explorer_jar_name" "$ms_path_explorer_dir/"

echo "$ms_path_explorer_jar_name successfully installed to $ms_path_explorer_dir"