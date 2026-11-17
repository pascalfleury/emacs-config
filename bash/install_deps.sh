#!/bin/bash
source "$(dirname $0)"/install.sh

APPDIR=${HOME}/Apps
[[ -d "${APPDIR}" ]] || mkdir -p "${APPDIR}"

# Install TaskJuggler
if [[ "$(uname -m)" == "x86_64" ]]; then
  if [[ "$(which tj3)" == "" ]]; then
    case "$(uname)" in
      Darwin)  brew install ruby ; sudo gem install taskjuggler ;;
      *)       install_pkg tj3 ;;
    esac
  fi
fi

install_pkg gnuplot

install_pkg cargo
install_pkg gcc
install_pkg g++

install_pkg -x direnv direnv

install_pkg -x rg ripgrep

# Install the vterm native library
install_pkg libvterm-dev

# Install PanDoc
if [[ "$(uname -m)" == "x86_64" ]]; then
  install_pkg pandoc
fi

# org-roam needs this binary
if [[ "$(uname -o)" == "Android" ]]; then
    install_pkg -x sqlite3 sqlite
else
    install_pkg -x sqlite3 sqlite3
fi
# Make sure there is a C compiler for emacsql-sqlite
[[ -n "$(which cc)" ]] || install_pkg -x cc clang

# Install reveal.js
if [[ -d "${APPDIR}/reveal.js" ]]; then
  echo "Reveal already installed"
else
  (cd ${APPDIR} && git clone https://github.com/hakimel/reveal.js.git)
fi

# Dependencies for PlantUML
install_pkg -x dot graphviz  # for some diagrams
install_pkg -x ditaa ditaa
install_pkg -x wget wget

# Get a recent version of the PlantUML jar file.
JARFILE="${APPDIR:-$HOME/Apps}/plantuml.jar"
INSTALLED_JAR=$(readlink -f "${JARFILE}")
declare -i last_modified=$(stat -c %Y "${INSTALLED_JAR}" 2>/dev/null || echo "0")
age_in_days=$(( ( $(date +%s) - last_modified ) / 86400 ))

if [[ ! -e "${JARFILE}" ]] || (( age_in_days > 90 )); then
  LATEST_JAR="$(wget -O - 'https://plantuml.com/en/download' | grep GPL | grep jar | sed -e 's,.* href=",,' -e 's,".*,,' | head -n 1)"
  (cd "$(dirname "${JARFILE}")" && wget -O $(basename "${LATEST_JAR}") "${LATEST_JAR}")
  echo "New installed version is $(basename "${LATEST_JAR}") [age was ${age_in_days} days]"
  ( cd "$(dirname "${JARFILE}")" && ln -s -f $(basename "${LATEST_JAR}") $(basename "${JARFILE}"))
  ls -l "${JARFILE}"
else
  echo "Latest version is ${INSTALLED_JAR} [age is ${age_in_days} days]"
fi
