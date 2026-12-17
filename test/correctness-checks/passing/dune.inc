(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:blank_before_fst_comment.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:blank_lines.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:break0_idempotence_issue.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:code_commenting_idempotence_issues.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:comment_at_eof_external.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:comment_at_eof_open.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:comment_at_eof_type.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:comment_at_eof_val.mli}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:comment_between_functor_and_struct.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:comment_on_its_own_line_before_struct.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:docstrings.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:empty_seq_erasure.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:end_of_file_docstrings_comment_blank_line.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:flush_hints_idempotence_issue.mli}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:long_comment_before_struct.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:long_comment_before_struct_after_multiline_header.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:minimal_comments_idempotence.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:moving-comments_1.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:moving-comments_2.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:moving-comments_3.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:moving-comments_4.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:multiline_preceeding.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:post_unreachable_spacing.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:start_of_file_blank_lines_docstring_comment.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:start_of_file_newline_docstring_comment.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 14 %{dep:string_split.14.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 14 %{dep:string_split_bb.14.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 16 %{dep:string_split_trailing.16.ml}))))

(rule
  (alias runtest)
  (action
    (ignore-stdout
      (run ../../../bin/main.exe style --idempotence-check --ast-check
          --width 90 %{dep:trailing_semi.ml}))))

