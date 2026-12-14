# Run a process and return its output.
# @category System
# @param ~timeout Cancel process after `timeout` has elapsed. Ignored if negative.
# @param ~env Process environment
# @param ~inherit_env Inherit calling process's environment when `env` parameter is empty.
# @param ~log_errors Log details if the command does not return 0.
# @param ~args Arguments of the program, run with no shell. See `process.run`.
# @param command Command line to run, or program to run with `args`.
def process.read(
  ~timeout=(-1.),
  ~env=[],
  ~inherit_env=true,
  ~log_errors=true,
  ~args=null,
  command
) =
  p =
    process.run(
      command,
      args=args,
      timeout=timeout,
      env=env,
      inherit_env=inherit_env
    )

  if
    log_errors and (p.status != "exit" or p.status.code != 0)
  then
    description =
      null.case(
        args,
        {command},
        fun (args) -> process.quote.command(command, args=args)
      )

    log.important(
      "Failed to execute `#{description}`: #{p.status} (#{p.status.code}) #{
        p.stdout
      } #{p.stderr}"
    )
  end

  p.stdout
end

# Run a process and return the list of its output lines.
# @category System
# @param ~timeout Cancel process after `timeout` has elapsed. Ignored if negative.
# @param ~env Process environment
# @param ~inherit_env Inherit calling process's environment when `env` parameter is empty.
# @param ~log_errors Log details if the command does not return 0.
# @param ~args Arguments of the program, run with no shell. See `process.run`.
# @param command Command line to run, or program to run with `args`.
def process.read.lines(
  ~timeout=(-1.),
  ~env=[],
  ~inherit_env=true,
  ~log_errors=true,
  ~args=null,
  command
) =
  s =
    process.read(
      command,
      args=args,
      timeout=timeout,
      env=env,
      inherit_env=inherit_env,
      log_errors=log_errors
    )

  r/\r?\n/.split(s)
end

# Return true if process exited with 0 code.
# @category System
# @param ~timeout Cancel process after `timeout` has elapsed. Ignored if negative.
# @param ~env Process environment
# @param ~inherit_env Inherit calling process's environment when `env` parameter is empty.
# @param ~args Arguments of the program, run with no shell. See `process.run`.
# @param command Command line to test, or program to run with `args`.
def process.test(
  ~timeout=(-1.),
  ~env=[],
  ~inherit_env=true,
  ~args=null,
  command
) =
  p =
    process.run(
      command,
      args=args,
      timeout=timeout,
      env=env,
      inherit_env=inherit_env
    )

  p.status == "exit" and p.status.code == 0
end

# Read some value from standard input (console).
# @category System
# @param ~hide Hide typed characters (for passwords).
def read(~hide=false) =
  if
    hide
  then
    process.run(
      "stty -echo"
    )
  end
  s =
    list.hd(
      default="",
      process.read.lines(
        "read BLA && echo $BLA"
      )
    )
  if
    hide
  then
    process.run(
      "stty echo"
    )
  end
  print("")
  s
end
