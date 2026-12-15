[
  (
    # To find infinite recursion in NixOS option docs:
    # builtins.trace opt.loc
    [ docOption ] ++ optionals subOptionsVisible subOptions
  )
  (
    # Filter out git
    baseName == ".gitignore"
    || (type == "directory" && baseName == ".git")
    || (
      type == "directory"
      && (
        baseName == "target"
        || baseName == "_site"
        || baseName == ".sass-cache"
        || baseName == ".jekyll-metadata"
        || baseName == "build-artifacts"
      )
    )
    || (type == "symlink" && lib.hasPrefix "result" baseName)
    || (type == "directory" && (baseName == ".idea" || baseName == ".vscode"))
    || lib.hasSuffix ".iml" baseName
    # some other comment
    || baseName == "Cargo.nix"
    || lib.hasSuffix "~" baseName
    || builtins.match "^\\.sw[a-z]$$" baseName != null
    # a third comment
    || builtins.match "^\\..*\\.sw[a-z]$$" baseName != null
    || lib.hasSuffix ".tmp" baseName
    ||
      # fourth comment
      lib.hasSuffix ".bak" baseName
    ||
      # fifth comment
      baseName == "tests.nix"
    # comment on operator inside
    || baseName == "tests.nix"
    # comment absorbable term
    || { }
    # comment absorbable term 2
    || {
      foo = "bar"; # multiline
    }
    # comment on function application
    || foo bar baz
    # comment on function application 2
    || foo bar baz [
      1
      2
    ]
    # comment on other
    || foo ? bar
  )
  # Filter out nix-build result symlinks
  (type == "symlink" && lib.hasPrefix "result" baseName)
  (
    # Filter out nix-build result symlinks
    (type == "symlink" && lib.hasPrefix "result" baseName)
    # Filter out sockets and other types of files we can't have in the store.
    || (type == "unknown")
    ||
      # Filter out sockets and other types of files we can't have in the store.
      (type == "unknown")
    # Filter out sockets and other types of files we can't have in the store.
    || (type == "unknown")
  )
  (
    # Don't bother wrapping unless we actually have plugins, since the wrapper will stop automatic downloading
    # of plugins, which might be counterintuitive if someone just wants a vanilla Terraform.
    if actualPlugins == [ ] then
      terraform.overrideAttrs (orig: {
        passthru = orig.passthru // passthru;
      })
    else
      lib.appendToName "with-plugins" (
        stdenv.mkDerivation {
          inherit (terraform) meta pname version;
          nativeBuildInputs = [ makeWrapper ];
        }
      )
  )
  (
    if
      (cpu.family == "arm" && cpu.bits == 32)
      || (cpu.family == "sparc" && cpu.bits == 32)
      || (cpu.family == "m68k" && cpu.bits == 32)
      || (cpu.family == "x86" && cpu.bits == 32)
    then
      execFormats.aout
    else
      execFormats.elf
  )
  (
    [
      aaaaaaaaaaaaa
      aaaaaaaaaaaaa
    ]
    +
      [
        bbbbbbbbbbbbbb
        bbbbbbbbbbbbbbb
      ]
      * [
        ccccccccccccccc
        ccccccccccccccccccc
      ]
  )
  (
    [
      aaaaaaaaaaaaa
      aaaaaaaaaaaaa
    ]
    * [
      bbbbbbbbbbbbbb
      bbbbbbbbbbbbbbb
    ]
    + [
      ccccccccccccccc
      ccccccccccccccccccc
    ]
  )

  (
    [
      1
      2
      3
    ]
    / [
      4
      5
      6
    ]
    / [
      7
      8
      9
    ]
  )
  (
    [
      1
      2
      3
    ]
    ++ [
      4
      5
      6
    ]
    ++ [
      7
      8
      9
    ]
  )

  (
    [
      some
      flags # multiline
    ]
    ++ [ short ]
    ++ [
      more
      stuff # multiline
    ]
    ++ (if foo then [ bar ] else [ baz ])
    ++ [ ]
    ++ (optionals condition [
      more
      items
    ])
  )

  # Test precedence
  (
    aaaaaaaaaaaaaaa
    + bbbbbbbbbbbbbbbbbbbb
    + ccccccccccccccccccccccccccc
    + ddddddddddddddddddddddd * eeeeeeeeeeeeeeeeeeeeeeee
    +
      ffffffffffffffffffffffffff
      *
        gggggggggggggggggggggggg
        ++ hhhhhhhhhhhhhhhhhhhhhhhhhhh
        ++ iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii
      * jjjjjjjjjjjjjjjjjjjjj
  )

  # Logical precedence
  (
    assert pipewireSupport -> !waylandSupport || !webrtcSupport -> pipewireSupport;
    if
      aaaaaaaaaaaaaa && bbbbbbbbbbbb
      || cccccccccccccccccccc && ddddddddddddddddd
      || eeeeeeeeeeeeeeeeeeee && fffffffffffffffffffffffffff
    then
      [ ]
    else if
      aaaaaaaaaaaaaaaaaaaaa
      || bbbbbbbbbbbbbbbbbbb && cccccccccccccccccccccccccccccccc
      || ddddddddddddddddd && eeeeeeeeeeeeeeeeeeee
      || fffffffffffffffffffffffffff
    then
      [ ]
    else if
      aaaaaaaaaaaaaa && bbbbbbbbbbbb && aaaaaaaaaaaaaa && bbbbbbbbbbbb
      ||
        cccccccccccccccccccc
        && ddddddddddddddddd
        && cccccccccccccccccccc
        && ddddddddddddddddd
      ||
        eeeeeeeeeeeeeeeeeeee
        && fffffffffffffffffffffffffff
        && eeeeeeeeeeeeeeeeeeee
        && fffffffffffffffffffffffffff
    then
      [ ]
    else
      { }
  )

  # Indentation
  (
    [
      #multiline
      zip
      zlib
    ]
    ++ [
      (if (lib.versionAtLeast version "103") then nss_latest else nss_esr)
    ]
  )

  # Indentation with parenthesized multiline function call
  (
    [
      1
      2
      3
    ]
    ++ (isOneOf item [
      1
      2
      3
      4
    ])
    ++ isOneOf item [
      1
      2
      3
      4
    ]
  )
  # Interaction with function calls
  (
    g {
      # multiline
      y = 20;
    }
    * f {
      # multiline
      x = 10;
    }
    +
      g {
        # multiline
        y = 20;
      }
      * h {
        # multiline
        z = 30;
      }
  )

  # Experimental pipe operators

  # Single pipe: stays on one line if it fits
  (a |> b)
  # Single pipe on multiple lines stays multi-line
  (
    a
    |> b
  )
  (
    a
    |> b
  )
  # Single pipe that doesn't fit on one line: expands
  (
    a
    |> b c d "very long argument should justify splitting this over multiple lines"
  )

  # Chain of 2 pipes stays on one line if it fits
  (a |> b |> c)
  # Chain of 2 pipes on multiple lines stays multi-line
  (
    a
    |> b
    |> c
  )

  # Chain of 3+ pipes always expands
  (
    x
    |> f
    |> g
    |> h
  )

  # Long chain
  (
    1
    |> (n: n + 1)
    |> (n: n + 1)
    |> (n: n + 1)
    |> (n: n + 1)
    |> (n: n + 1)
    |> (n: n + 1)
    |> (n: n + 1)
  )

  # Pipes in a binding
  {
    foo = a |> b;
    bar = a |> b |> c;
    baz =
      a
      |> b;
    qux = a |> b;
    pipeExample =
      1
      |> (n: n + 1)
      |> (n: n + 1)
      |> (n: n + 1);
  }

  # Pipes with function application
  (
    a
    |> f x
    |> g y z
    |> h
  )

  # Backward pipes
  (c <| b <| a)
  (
    c
    <| b
    <| a
  )

  # Pipes with absorbable terms (sets, lists)
  (a |> f |> g { })

  (
    a
    |> f
    |> g [
      1
      2
      3
    ]
  )

  # Pipes with comments
  (
    a
    |> b # comment
    |> c # inline comment
    |> d
  )

  # Pipe in let binding
  (
    let
      y = a |> b;
      z = a |> b |> c;
      x =
        a
        |> f
        |> g
        |> h;
    in
    x <| y <| z
  )

  # Pipes with extra whitespace (should be normalized)
  (a |> b)
  (
    a
    |> b
    |> c
  )

  # Pipes with comments in various positions
  (
    a
    # transform first
    |> b
    |> c
    |> d
  )
  (
    a # the input
    |> b
    |> c
  )

  # Multi-line operand with inline pipe still collapses
  (a b |> c)

  # Member checks and chained presence checks

  # Simple member check
  (a ? b)
  # Member check with a selector path
  (a ? b.c.d)
  # Chained presence checks
  ({ } ? foo ? bar)
  ({ } ? a ? b ? null)
  # Chained presence checks with selector paths and quoted/interpolated selectors
  (a ? b.c.d ? e."f".${g} ? h.i)
  (config ? services.nginx.enable ? services.httpd.enable ? false)
  # Whitespace is normalized
  (a ? b ? c ? d)
  (a ? b ? c)
  # Member check on a selection
  (a.b ? c ? d)
  # Parenthesized member check as the left operand
  ((a ? b) ? c)
  # Interaction with other operators
  (a ? b || c ? d ? e)
  (!(a ? b ? c) && a ? b)
  (if a ? b ? c then a.b else null)
  # Chained presence checks in bindings
  {
    x = a ? b ? c;
    y = a ? b ? c; # trailing comment
  }
  # A long chain breaks between the presence checks
  (
    aaaaaaaaaaaaaaaaaaaaaaaaaa
      ? bbbbbbbbbbbbbbbbbb
      ? cccccccccccccccccc
      ? dddddddddddddddddd
      ? eeeeeeeeeeeeeeeeee
  )
  # A member check that breaks as the operand of an operation that also breaks:
  # the question mark is indented past the subject
  (
    bus_type.name == "PCI"
    && devices
      ? "${vendorHex}:${deviceHex}:${subVendorHex}:${subDeviceHex}/${baseClassHex}-${subClassHex}-${revisionHex}"
  )
  # Comments between presence checks
  (
    a  # one
      ? b # two
      ? c
  )
  # Non-empty block comments become line comments (moved above the question mark); empty ones are dropped
  (
    a
      # x
      ? b.c
  )
  (
    a
      ? b # y
      ? c
  )
  (
    a
      # x
      ? b # y
      ? c
      ? d.e
  )
]
