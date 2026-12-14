%include "../test.liq"

# `process.run(args=...)` passes each argument to the program verbatim, with no
# shell, before the scheduler starts (synchronous path) and after it
# (asynchronous path).
dir = file.temp_dir(cleanup=true, "liq-process-args", "")
marker = "#{dir}/pwned"
hostile =
  [
    "$(touch #{marker})",
    "`touch #{marker}`",
    "; touch #{marker}",
    "&& touch #{marker}",
    "| touch #{marker}",
    "> #{marker}",
    "'",
    '"',
    "a b",
    "",
    "line\nbreak",
    "*",
    "-n",
    "%s",
    "\\"
  ]

expected = string.concat(list.map(fun (arg) -> "#{arg}\000", hostile))

def check_argv(context) =
  p = process.run(args=["%s\\0", ...hostile], "printf")
  if
    p.status != "exit" or p.status.code != 0
  then
    "#{context}: printf did not run: #{p.status} #{p.status.code} #{
      p.status.description
    } #{p.stderr}"
  elsif
    p.stdout != expected
  then
    "#{context}: arguments not passed verbatim: #{string.quote(p.stdout)}"
  else
    ""
  end
end

def check_marker(context) =
  file.exists(marker)
    ? "#{context}: an argument was executed"
    : ""
end

def check_env(context) =
  p =
    process.run(
      env=[
        (
          "LIQ_PROBE",
          "a b $(touch #{marker})"
        )
      ],
      inherit_env=false,
      args=["LIQ_PROBE"],
      "printenv"
    )

  if
    p.stdout !=
      "a b $(touch #{marker})\n"
  then
    "#{context}: environment not passed: #{p.status} #{string.quote(p.stdout)}"
  else
    ""
  end
end

# Where the system reports a failed exec to the parent, the status is
# `exception`, otherwise the child exits with 127 as a shell would.
def check_missing(context) =
  p = process.run(args=[], "liq-no-such-program")
  if
    p.status != "exception" and (p.status != "exit" or p.status.code != 127)
  then
    "#{context}: missing program gave status #{p.status}"
  else
    ""
  end
end

def check_all(context) =
  list.filter(
    fun (message) -> message != "",
    [
      check_argv(context),
      check_marker(context),
      check_env(context),
      check_missing(context)
    ]
  )
end

synchronous_errors = check_all("synchronous")

def check() =
  errors = [...synchronous_errors, ...check_all("asynchronous")]
  p = process.run(timeout=0.5, args=["30"], "sleep")
  errors =
    p.status == "timeout"
      ? errors
      : [
        ...errors,
        "asynchronous: sleep was not timed out: #{p.status}"
      ]

  if
    errors != []
  then
    test.fail(string.concat(separator="\n", errors))
  else
    test.pass()
  end
end

test.check(check)
