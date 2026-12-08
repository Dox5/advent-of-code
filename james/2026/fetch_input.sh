#!/usr/bin/env bash

# Create a cookie-store file using the netscape format documented in the curl
# manual (https://curl.se/docs/http-cookies.html).
#
# Don't be a numpty and commit your cookie though! (add to git ignore)
#
# Note these are TAB separated!
# adventofcode.com	FALSE	/	TRUE	0	session	<cookie-value-from-browser>

YEAR=${YEAR:-2026}

if [[ -z "$DAY" ]] ; then
    echo "Please set DAY"
    exit 1
fi

echo "Fetching input for ${YEAR}-${DAY}"

AOC_DAY=$(printf "%d" ${DAY})
OUTPUT=$(printf "day%0.2d.txt" ${DAY})

exec curl -o "inputs/${OUTPUT}" --cookie cookie-store "https://adventofcode.com/${YEAR}/day/${DAY}/input"
