" set the swap dir to a prominent place.
se dir=~

" tabs occupy two characters.
se ts=2
se sw=0 " indent by ts.

" show typos.
se spell

" use Bash style file tab completion.
se wim=list:longest

" route middle mouse single, double, triple, and quadruple clicks to left click
" instead of paste. I frequently click the middle mouse button accidentally.
map <MiddleMouse>   <LeftMouse>
im  <MiddleMouse>   <LeftMouse>
map <2-MiddleMouse> <LeftMouse>
im  <2-MiddleMouse> <LeftMouse>
map <3-MiddleMouse> <LeftMouse>
im  <3-MiddleMouse> <LeftMouse>
map <4-MiddleMouse> <LeftMouse>
im  <4-MiddleMouse> <LeftMouse>

" search.
se hls  " highlight matches.
se is   " as typed.
se ic   " ignore case.
se scs  " unless capital(s) are used.
se nows " and don't wrap back to the top of buffer.

syn on " enable syntax highlighting.

se list " show non-printing characters specified by lcs.
se lcs=tab:»\ ,trail:·

se expandtab " use spaces for tabs.

"se co=80    " startup width
"se lines=40 " and height.

se tpm=100 " permit up to 100 tabs open simultaneously.

se bo=all " disable audible and visual bells.

" make undo more granular when entering text.
ino <Space> <Space><C-g>u

se lbr  " wrap at characters specified by brk.

" remove toolbar (icons) and menubar (file, edit, ...).
se go-=m
