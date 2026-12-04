autocmd BufReadPost,BufNewFile *.bazelrc,*bazel.rc* set ft=bazelrc
autocmd BufReadPost,BufNewFile \CBUILD.*,*.star,*.sky,WORKSPACE.bzlmod set ft=bzl
