SYMLINK="find dist-newstyle -iname \"*.jsexe\" -exec ln -rfs {} assets \;"

find . -iname "*" \
  -not -path "./dist-newstyle/*" \
  -not -path "./.git/*" \
  | entr sh -c \
  "cabal build --ghcjs && echo \"$(tput setab 2; tput setaf 0)Build succeeded$(tput sgr 0)\" && $SYMLINK || echo \"$(tput setab 1; tput setaf 0)Build failed$(tput sgr 0)\""
