# .emacs.d

Emacs configuration (`early-init.el`, `init.el`).

## Running daemon
The user sometimes runs an Emacs daemon.
- If a daemon runs, ask before you load config changes, make temporary changes or run tests in it. Tests in the daemon help diagnose issues the user sees.

### Sandbox
The Bash sandbox blocks the daemon socket and hides the processes outside the sandbox.
- If `emacsclient` fails with `Operation not permitted`, the result is unknown. Do not read it as "no daemon".
- Do not use `pgrep` or `ps` to find the daemon. They show only the processes in the sandbox.
- If the result is unknown and a Terminal panel tool (`run_in_terminal`) is available, run each `emacsclient` command there. That shell runs outside the sandbox. Read the output with `read_terminal`.
- If no Terminal panel tool is available, look for the socket file `$XDG_RUNTIME_DIR/emacs/server`. If it exists, a daemon probably runs. Give the user each `emacsclient` command. Wait for the result before you continue.

### Edit files
Edit files with the direct file edit tools. `global-auto-revert-mode` in `init.el` reverts open buffers in the daemon after the edit. Do not revert them manually.
- Before you edit an existing file, run `emacsclient --eval t`. If it fails with `can't find socket`, no daemon runs. Edit the file. If it fails for another reason, see Sandbox.
- If a daemon runs, check for unsaved changes in the buffer of the file. If the result is `t`, stop and ask the user. This check does not need approval:
  `emacsclient --eval '(let ((buffer (find-buffer-visiting "/abs/path/to/file"))) (and buffer (buffer-modified-p buffer)))'`
- After the edit, ask before you evaluate the change in the daemon.

### Refresh after git
Run git in the shell. Shell git does not update VC, diff-hl or Magit in the daemon.
- After a git write operation, run `emacsclient --eval t`. If it fails with `can't find socket`, no daemon runs. Do nothing more. If it fails for another reason, see Sandbox.
- If a daemon runs, run `refresh.el`. Examples of write operations: `commit`, `merge`, `switch`, `stash`, `reset`, `pull`.
- This refresh does not need approval.

Write this form to `refresh.el` in the scratchpad directory. Replace the repo path. Run `emacsclient --eval "$(cat <scratchpad>/refresh.el)"`.

```elisp
(let ((root "/abs/path/to/repo/"))
  ;; file-in-directory-p expands the default-directory of every buffer.
  ;; For a stale TRAMP buffer, TRAMP opens a new connection.  With
  ;; non-essential, TRAMP uses only connections that are already open.
  (let ((non-essential t))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (file-in-directory-p default-directory root)
          (cond
           ;; Revert now. global-auto-revert-mode reverts later, so the
           ;; Magit refresh below sees stale buffers.
           ((and buffer-file-name
                 (not (buffer-modified-p))
                 (not (verify-visited-file-modtime)))
            (revert-buffer t t t))
           (buffer-file-name
            (vc-refresh-state)
            (when (bound-and-true-p diff-hl-mode)
              (diff-hl-update)))
           ((derived-mode-p 'vc-dir-mode)
            (vc-dir-refresh)))))))
  (let ((default-directory root))
    (when (fboundp 'magit-refresh-all)
      (magit-refresh-all))))
```

## Batch tests
- To test a change in batch Emacs, write an ERT test file. Do not test with only `--eval` forms.
- Put the file where it stays if the user keeps it:
  - For a feature of `early-init.el` or `init.el`: `test/<feature>-tests.el`.
  - For a package in `lisp/<pkg>/`: `lisp/<pkg>/<pkg>-tests.el`.
  - If a test file for the feature exists, add the tests to it.
- In the Commentary of a new file, write the command that runs it.
- Run it with `emacs -Q --batch ... -f ert-run-tests-batch-and-exit`.
- After the tests run, ask the user with AskUserQuestion whether to keep the tests in the checkout as part of the commit.
  - If the user says yes, keep the file and include it in the commit. Put a comment directly above the code of the new feature. In the comment, give the path of the test file.
  - If the user says no, remove the new file, or remove the added tests from an existing file.

## Python
- Type-check Python code with `basedpyright` in the stricter `recommended` mode. `pyrightconfig.json` sets `"typeCheckingMode": "recommended"`. Do not lower the mode.
- After a change to a Python file, run `basedpyright` at the top of this repo. Fix each error. Do not suppress an error with `# pyright: ignore` or `# type: ignore` without approval.
- If a type stub is too loose (for example it gives `Any` or a union that the code never gets), narrow the type with `isinstance` or `cast`. Put a comment above it that says why.

## Emacs Lisp

### Named functions
- Prefer named functions to anonymous functions. If you put a function in a hook, an advice, a variable, a key binding or a capture template, define it with `defun` and use its name. Reasons: a backtrace shows the name, `debug-on-entry`, `trace-function` and `edebug-defun` work, and evaluating a changed `defun` replaces the old definition. A changed lambda on a hook adds a second copy.
- This rule overrides the rule against single-use abstractions.
- Exception: a short lambda that the called function uses immediately and does not keep. Examples: the function argument of `mapcar`, `seq-filter` or `org-map-entries`.
- Give each new function of the config the prefix `my/`.
- In a `use-package` block, define the function in `:preface`. `:hook`, `:bind` and `:custom` can use the function before `:config` runs.

### Bind arguments
- If an argument of a function call is a function call, bind that argument to a name with `let` or `let*`. Then pass the name.
- These forms are exempt. Their arguments can be function calls:
  - Special forms and macros that control evaluation. Examples: `and`, `or`, `not`, `if`, `when`, `unless`, `cond`, `pcase`, `progn`, `while`, `dolist`, `condition-case`, `save-excursion`, `with-*`.
  - Assignment and definition forms. Examples: `setq`, `setopt`, `defvar`, `defcustom`, `add-to-list`.
  - `lambda` forms.
- A call with no arguments, such as `(point)` or `(buffer-name)`, does not need a binding.
- Give each binding a name that a reader understands before they read its value.
- If you cannot find such a name, change the nesting. Put more calls in the value, or split the value into more bindings.
- If a binding uses an earlier binding, use `let*`.
- Apply this rule only to code that you add or change.

Example:

```elisp
;; Do not write:
(message "%s" (string-trim (buffer-substring-no-properties
                            (line-beginning-position)
                            (line-end-position))))

;; Write:
(let* ((line (buffer-substring-no-properties
              (line-beginning-position)
              (line-end-position)))
       (trimmed (string-trim line)))
  (message "%s" trimmed))
```

### Portability
The config runs on Linux (any distribution), macOS (GUI and terminal) and native Windows. Write each change so that it works on all of them.
- If code needs an external program, test for it with `executable-find`. If the program is missing, keep the Emacs default or skip the feature. Do not signal an error at startup.
- Test `system-type` only if the OS itself is the dependency. Examples: a pty, flatpak, the PATH of macOS GUI Emacs. Do not test for a Linux distribution.
- To skip a package on an OS, wrap the `use-package` form in `when` or `unless`. Do not use `:if`. Reason: use-package installs an `:ensure` package even if `:if` is nil.
- If you use an option that only GNU tools accept, add a fallback. Example: `ls --group-directories-first` fails with BSD `ls` on macOS.
- Do not hard-code Unix paths such as `/tmp` or `/usr/bin`. Use `temporary-file-directory` and `executable-find`. Build file names with `expand-file-name` or `file-name-concat`.
- To run a program, prefer `call-process` or `make-process` with a list of arguments. A shell string for `shell-command` runs in cmd.exe on Windows.
- If a setting uses a path that exists only on one machine, set it only if `file-directory-p` or `file-exists-p` is true.
- To test a branch for another system, stub `executable-find` with `cl-letf` and bind `system-type` with `let` in an ERT test.

### Library design (MVC)
Design each package in `lisp/<pkg>/` as three layers: Model, View and Controller. This rule does not apply to `early-init.el` and `init.el`.

- Model: the data and the rules of the domain. Example: a compose stack and the argument list of a command.
- View: the display of Model data. Examples: buffers, text properties, faces, overlays, mode lines, `message`.
- Controller: the link between the user or Emacs and the Model. Examples: interactive commands, keymaps, modes, hooks, timers, processes, file and network I/O, `defcustom`.

Dependencies:
- The Model does not name a View or Controller function or variable.
- The View reads the Model. It does not change the Model.
- The Controller calls the Model and the View.

Notification (observer pattern):
- If a change in the Model must update the View, the Model notifies subscribers. Keep the subscribers in a slot of the Model object, as a list of functions. After a change, call each subscriber with `funcall` and give it the object and an event.
- The Controller adds View functions as subscribers. Thus the Model updates the View but does not know it.
- Do not use Emacs hooks (`add-hook`, `run-hooks`) for Model notification.

Asynchronous work:
- Processes, timers, process filters and sentinels are Emacs-specific. Put them in the Controller.
- Write the Model as a state machine that takes events. The Controller gives each async event to the Model (for example "output received", "process exited"). The Model changes its state and notifies its subscribers.
- If the Model starts async work, it gets a runner function from the Controller and calls it with `funcall`. The runner calls back into the Model when the work finishes.

#### Model
- Write the Model with OOP or a DSL:
  - OOP: `cl-defstruct` for types. Use `:include` for slots that types share.
  - DSL: a macro that defines Model objects from a declarative form. Its expansion obeys the rules of this section.
- Use `cl-defgeneric` and `cl-defmethod` only if both conditions are true:
  - Each type needs different code, not only a different value.
  - Another package adds types. A test type does not count.
- For a fixed set of types, write one function with `cl-etypecase`.
- Do not define a generic function that has only one method.
- Write the Model so that a port to Common Lisp or another Lisp-2 changes only names:
  - Use `cl-lib` forms that have a Common Lisp equivalent (`cl-defstruct` → `defstruct`, `cl-loop` → `loop`, `cl-check-type` → `check-type`).
  - Use `#'name` for a function argument and `funcall` or `apply` for a function value (for example a subscriber or a runner). Do not call a variable as a function by its name.
  - Use lexical binding. Do not rely on dynamic binding of ordinary variables.
  - Use only portable data: numbers, strings, symbols, conses, lists, vectors, structures and hash tables made with `make-hash-table`.
  - Return values. Do not write to buffers, the echo area or files.
  - Do not use buffers, markers, windows, frames, processes, text properties, overlays, faces, keymaps, hooks, advice, `interactive`, `defcustom` or `user-error`.
- If the Model needs an Emacs-only function (for example `expand-file-name`, `string-join`), call it in one small named host function of the package. A port then replaces only that function. Put a comment above it: `;; Host function: Emacs-only.`
- Signal Model errors with `error` or with a condition from `define-error`. The Controller turns them into `user-error` where the user caused them.
- Test the Model in ERT without buffers, processes or a daemon. To test notification, add a subscriber that records its events. To test async work, give the Model a runner that calls back at once.

#### View and Controller
- Use Emacs features freely in the View and the Controller.
- Keep them thin. If code decides something about the domain, move it into the Model.

#### Layout
- Keep each package in one file, `<pkg>.el`, with the sections `;;;; Model`, `;;;; View` and `;;;; Controller`, in this order. Size alone is not a reason to split.
- Split a package into `<pkg>-model.el`, `<pkg>-view.el` and `<pkg>.el` (Controller and entry point) only as a second choice. Ask the user before you split.
