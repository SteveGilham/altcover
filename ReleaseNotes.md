Q. Never mind the fluff -- how do I get started?

A. Start with the Quick Start guide : https://github.com/SteveGilham/altcover/wiki/QuickStart-Guide and 
read the FAQ : https://github.com/SteveGilham/altcover/wiki/FAQ

# (Indori series release 7)

# 9.1.2 (Indori series release 6)

* [EXPERIMENTAL] Allow AltCover to be used as a test runner for the new Microsoft.Testing.Platform based test frameworks.
  * The project must set `IsTestProject` to `true` in the project file or in a `Directory.Build.props` file, because NuGet imports the AltCover build files before `Directory.Build.targets`. `Microsoft.NET.Test.Sdk` sets it, but some test frameworks do not when they run on Microsoft.Testing.Platform. Without it, `/p:AltCover=true` does nothing.
  * Only the default launch of the test application is supported: the apphost, or `dotnet exec` of the target path when `UseAppHost` is `false`. Arguments after the target path are kept. For any other `RunCommand` or `RunArguments` (for example a .NET Framework target), AltCover writes a warning and the tests of that target framework run without coverage.
  * `/p:AltCoverInPlace=true` is not yet supported. With a supported launch, it stops the run with an error.
  * `/p:AltCoverFailFast` and `/p:AltCoverShowSummary` have no effect. `/p:AltCoverVerbosity` sets the output of `AltCover Runner`, which `dotnet test` shows when a test application fails. At the default `Info`, it includes the command line of the test application and the coverage summary.
  * `/p:AltCoverThreshold` is modified so that the appropriate Microsoft Testing Platform return code is always passed out to the build infrastructure
  * `dotnet test --list-tests` also runs under `AltCover Runner`. It overwrites the coverage report with the coverage of the discovery run.
  * `dotnet test --test-modules` does not build the project, so AltCover does not run.
  * `dotnet run /p:AltCover=true` on such a project also runs it under `AltCover 

# 9.0.189 (Indori series release 5)

* Fix issue #309 - resolve a long standing lurking race condition when starting coverage recording

# 9.0.184 (Indori series release 4)

* Net11.0 support - maintenance release
* Fix issue #299 - Select correct AltCover binaries when testing with VSTest under MSBuild for .Net Framework
* Move to Fake 6.2.0 for all purposes, ending legacy support for 6.1.x
* [BREAKING] Minimum platforms for the tools and API are `net472`, `netstandard2.0` and `net10.0`. *NOTE* the recorder assembly still targets `net20` (or `net46` when `async` is detected)
* [NOT YET SUPPORTED] The `dotnet test` integration still only intercepts VSTest calls; support for the newer testing framework option **is still TODO** [issue #270]

# 9.0.145 (Indori series release 3)

* Fix issue #266 - allow an environment variable `ALTCOVER_REPORT_FILE` to supply a report file full path location for `--portable` mode. 
  * If not set, co-locate with the recorder assembly, and if that assembly is loaded from memory and has no location, expect it in the current directory. 
  * This fallback series is arranged to protect from null path exceptions (but not self-inflicted ones from invalid `ALTCOVER_REPORT_FILE` values) for the default case where the report file full path is stored in the recorder assembly but memory-loaded assemblies are used.
  * **Note** in cases, as with some memory-loaded assembly usage, where program termination events will not be fired across all instrumented assemblies, proper AltCover use will include use of the pause/resume feature with the `--save` (and possibly `--eager`) flag(s) will be required.

# 9.0.102 (Indori series release 2)
* Net10.0 support
* Fix issue #238 - some symbol errors cause instrumentation to abort rather than skip that assembly.
* Move to Fake 6.1.4 for all purposes, ending legacy support for 6.0.x
* Move to Cake 6.0.0 for all purposes, ending legacy support for 5.x

# 9.0.1 (Indori series release 1)
* Net9.0 support
* [BREAKING] Minimum platforms for the tools and API are `net472`, `netstandard2.0` and `net8.0`. *NOTE* the recorder assembly still targets `net20` (or `net46` when `async` is detected)
* [BREAKING] SDK updates to latest current for Cake (5.0.0) and MSBuild (17.12.6) packages; build with Fake.build 6.1.3 but supports back to 6.0.0
* [BREAKING] API change : `--all` and `--eager` replace `--single` and `--defer`, so the default behaviour is now deferred (Unload/Exit time) reporting, and first visit only per context. *NOTE* in some cases, use of .Net Framework `AppDomain`s may require the use of `--eager` as the unload handler gives no guarantees about execution time.

# 8.9.3 (Habu series release 33)
* Add `-p/--package` and equivalents to specify package roots for Cobertura output for all coverage collection methods, plus the PowerShell `ConvertTo-Cobertura` cmdlet
* [ADVISORY] The Fake.build related assemblies (in the `altcover.api` and `altcover.fake` packages) support Fake 6.1.0
* [PERFORMANCE] revise the OpenCover to LCov conversion to speed the mapping of methods from source files.

⁋For previous releases (8.8.173 and earlier) go here -- [https://github.com/SteveGilham/altcover/blob/master/ReleaseNotes%20-%20Previously.md](https://github.com/SteveGilham/altcover/blob/master/ReleaseNotes%20-%20Previously.md)