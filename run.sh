#!/bin/bash

# Advent of Code 2025 Runner
# Usage: ./run.sh [day]
# Example: ./run.sh 01  or  ./run.sh 1  or  ./run.sh all

COURSIER_BIN="$HOME/.local/share/coursier/bin"
export PATH="$COURSIER_BIN:$PATH"

cd "$(dirname "$0")"

if [ -z "$1" ]; then
    echo "Usage: ./run.sh [day|all]"
    echo "Examples:"
    echo "  ./run.sh 1      - Run Day 01"
    echo "  ./run.sh 12     - Run Day 12"
    echo "  ./run.sh all    - Run all days"
    exit 1
fi

run_day() {
    day=$(printf "%02d" $1)
    file="src/main/scala/aoc/Day${day}.scala"
    if [ -f "$file" ]; then
        echo "=== Day $day ==="
        scala-cli run "$file" --scala 3.3.1 2>/dev/null || scala-cli run "$file"
        echo ""
    else
        echo "Day $day not found: $file"
    fi
}

if [ "$1" = "all" ]; then
    for i in $(seq 1 24); do
        run_day $i
    done
else
    run_day $1
fi
