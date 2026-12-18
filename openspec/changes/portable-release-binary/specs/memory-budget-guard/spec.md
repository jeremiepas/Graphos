## ADDED Requirements

### Requirement: RTS re-exec works when started through a dynamic loader

When the executable path reported for the process is a dynamic loader (its file name starts with
`ld-linux` or `ld.so`), the memory-budget re-exec SHALL run that loader with the path of the
Graphos binary as its first argument, followed by the RTS flags and the original arguments. When
the Graphos binary path cannot be determined, the process SHALL NOT re-exec; it SHALL log a WARN
that the run is uncapped because the binary was started through a loader, and SHALL continue
in-process.

#### Scenario: Started through the system loader
- **WHEN** `/lib64/ld-linux-x86-64.so.2 ./graphos ./src` starts with a derived budget
- **THEN** the child SHALL be `/lib64/ld-linux-x86-64.so.2 <abs path>/graphos +RTS -M<bytes> -RTS ./src` and the run SHALL complete under that limit

#### Scenario: Binary path unknown
- **WHEN** the process runs through a loader and the Graphos binary path cannot be determined
- **THEN** a `[memory]` WARN SHALL say the run is uncapped because of the loader, and the pipeline SHALL run in-process
