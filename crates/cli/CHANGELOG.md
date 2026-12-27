# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.3.8](https://github.com/ruffle-rs/rascal/compare/rascal_cli-v0.3.7...rascal_cli-v0.3.8) - 2026-12-27

### Other

- update Cargo.lock dependencies

## [0.3.7](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.3.6...rascal_cli-v0.3.7) - 2026-12-26

### Other

- Remove duplicate 'long' attribute

## [0.3.6](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.3.5...rascal_cli-v0.3.6) - 2026-09-06

### Other

- update Cargo.lock dependencies

## [0.3.5](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.3.4...rascal_cli-v0.3.5) - 2026-06-10

### Other

- release v0.3.3

## [0.3.4](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.3.2...rascal_cli-v0.3.4) - 2026-05-17

### Other

- release v0.3.2

## [0.3.0](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.2.7...rascal_cli-v0.3.0) - 2026-05-12

### Added

- *(api)* [**breaking**] Support having compile options on the builder directly, as that's where most of the actual "compiling" happens

## [0.2.3](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.2.2...rascal_cli-v0.2.3) - 2026-04-30

### Other

- Support network_sandbox (FileAttributes swf tag) through API and CLI

## [0.2.2](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.2.1...rascal_cli-v0.2.2) - 2026-04-29

### Other

- Move swf_version and frame_rate into structs with builder style API, for less breakage
- Add ProgramBuilder::add_pcode(path) and --pcode CLI

## [0.2.1](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.2.0...rascal_cli-v0.2.1) - 2026-04-22

### Other

- Install the CLI as `rascal`, not `rascal_cli`

## [0.2.0](https://github.com/Dinnerbone/Rascal/compare/rascal_cli-v0.1.2...rascal_cli-v0.2.0) - 2026-04-22

### Other

- Update version to 0.2.0
- Move all internal crates to just modules
- Add a bunch of crate metadata
- Restructure everything to have a public crate 'rascal', which internally uses other crates
- Separate CLI help menu into different categories
- Add `--classpath` cli argument
- Add `--class` cli argument
- Allow multiple scripts to be specified on cli
- Add `--output` cli argument
- Add --frame-rate option, defaults to 24fps
- Add -v (or --swf-version) to cli
- Add swf_version to hir_to_pcode(program, swf_version)
- Codegen can spit out interfaces properly!
- Codegen now technically supports multiple modules
- Remove error generation from codegen, it's now infallible
- Introduce Error struct from as2 lib
- Introduce ProgramBuilder, for compiling multiple files
- Rename project from ruasc to Rascal
- Codegen can now emit errors
- Move codegen to own crate
- Allow compiling pcode files from cli
- Compile pcode to swfs
- Add pcode to_string impl
- Add pcode parser
- Restructure to a workspace with cli and as2 crates
