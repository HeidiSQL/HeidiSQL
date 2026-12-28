# Local Lazarus patches

Patches against the installed Lazarus sources, one directory
per Lazarus release: `5.0/` (5.0RC2 with FPC 3.2.4, used by CI on all
platforms) and `4.8/` (FPC 3.2.2, to be deleted shortly before the v13 release).
FPC patches live in `../fpc-patches/`, they are not applied by CI: the build
uses the patched mssql units in `../fpc-src/`. Format: git diff relative to the Lazarus root, applied in
file-name order; check with `git -C <lazarus-dir> apply --check <patch>`
(or `-R` to verify an applied patch). Never edit installed sources only:
always keep the patch file here.

After a Lazarus upgrade: verify `lazbuild --version`, create
the new version directory, re-apply what is still needed (see the notes
below), and do a clean heidisql build.

## Patches in 5.0 compared to 4.8 (checked with 5.0RC2, 2026-12-27)

| 4.8 patch | 5.0 |
|---|---|
| 0000, 0001, 0002, 0003, 0005 | dropped, contained upstream |
| 0004 | dropped, contained upstream (4d840c6866, ff108ae5b6) |
| 0006 | still needed, unchanged |
| 0007 | still needed, unchanged |
| 0008 | dropped, fixed in the Qt widgetset (a06ff019a9, issue #42632): `GetScrollPos` returns the slider position while handling a scrollbar action |
| 0009 | dropped, contained upstream (59d772891f) |
| 0010 | dropped, `RemoveSynTextView` now frees the view after reconnecting (59d772891f) |
| 0011 | only the header hunk, renamed to `0011-virtualtreeview-header-buffer-font-ppi` |
| 0012 | still needed, unchanged |
| - | new: `0013-virtualtreeview-dpi-resize-recursion`, see below |

Tested with the CI builds on 2026-12-27: Windows (moving between monitors with
different DPI), macOS HiDPI, Qt6 at 150%, Qt5 and GTK2.

## Patches with open upstream status

### 0011-virtualtreeview-buffer-font-ppi

Upstream commit 4ca245a455 (Lazarus main, issue
https://gitlab.com/freepascal.org/lazarus/lazarus/-/work_items/42702) fixed
the VirtualTree node-text buffer-PPI bug. 0011 covers the same spot (via
`Font.PixelsPerInch`, verified equivalent) plus an extra header-bitmap hunk
(`FHeaderBitmap.Canvas.Font.PixelsPerInch`) that is not fixed upstream.
Keep 0011 unchanged while staying on 4.8. Lazarus 5.0 contains the upstream
fix (69711bcc13), so `5.0/` only has the header hunk. Main fixes the header in
405b441432 (see below), drop the patch once a release contains that.
Background: `../hidpi.md`.

### 0012-themes-drawelement-for-ppi

VT's `PaintCheckImage` sized themed check boxes via
`GetDetailSizeForPPI(Font.PixelsPerInch)` but drew them with
`ThemeServices.DrawElement`, i.e. the system-DPI theme handle, so Windows drew
the 13px glyph on monitors whose DPI differs from the primary one. 0012 adds
`TThemeServices.DrawElementForPPI` (win32 override uses `GetThemeForPPI`) and
uses it in VT. Reported with this patch as
https://gitlab.com/freepascal.org/lazarus/lazarus/-/work_items/42717
(grids.pas has the same gap, not patched). Depends on the MetaDarkStyle
`IsTheme(hTheme, teButton)` line (`../../source/metadarkstyle/HEIDISQL-NOTES.md`),
else check boxes render light in dark mode on such monitors.

Upstream (Lazarus main, 2026-11-11): cc6e88ec30 adds
`ThemeServices.DrawElementForPPI` from this patch (same signature), d8815d6cb0
uses it in VT (same call as 0012) and also fixes grids.pas, TCheckboxThemed,
TCustomCheckCombo, TCheckListBox and TChartListbox. Not contained in 5.0RC2.
Keep 0012 for 4.8 and 5.0; drop it once a release contains both commits.

### 0013-virtualtreeview-dpi-resize-recursion (5.0 only)

Moving the window to a monitor with another DPI killed the app without a crash
dialog (stack overflow). Since 4cca89e05f (Lazarus 5.0) `DoAutoAdjustLayout`
also scales aligned controls, so an `alClient` tree gets new LCL bounds while
its window still has the old size. VT handled the `LM_SIZE` simulated by
`TWinControl.SendMoveSizeMessages` by updating its scrollbars. If that toggled
the horizontal one, Windows reported the old size back, which reset the LCL
bounds, and `WMSize` started over. 0013 ignores the simulated messages (no
`Size_SourceIsInterface` flag), the widgetset sends another one after the real
resize. Win32 only: on gtk2 the same check makes scrollbars disappear after
resizing, and gtk2, gtk3 and Qt6 do not have the recursion.

Reported as https://gitlab.com/freepascal.org/lazarus/lazarus/-/work_items/42856.
Fixed in Lazarus main by 6efb748623 and d581d44653 (2026-12-28), 0013 is the same
code. Drop it once a release contains both commits.

## Upstream fix without local patch: VT node heights on DPI change

VT does not scale `DefaultNodeHeight` / `NodeHeight[Node]` on a DPI change.
Fixed upstream in Lazarus main for
https://gitlab.com/freepascal.org/lazarus/lazarus/-/work_items/42716 by
405b441432 (new `TBaseVirtualTree.DoAutoAdjustLayout` scaling default and
per-node heights, header font PPI in `PaintHeader`, `ScaleFontsPPI` for the
header font). Related: 43fd7bce86 fixes list item heights in TCheckListBox,
TColorBox, TColorListBox, TChartListbox. Both deliberately not backported to
`fixes_5` (maintainer is unsure about non-Windows widgetsets), so neither 4.8
nor 5.x contain them; earliest release would be 6.0 unless merged into fixes
later (status 2026-11-15).

405b441432 as committed crashes HeidiSQL at startup: its loop uses
`GetFirst`/`GetNext`, which call `InitChildren` and fire `OnInitChildren`
already from `TCustomForm.AfterConstruction` (AV in
`treeQueryHelpersInitChildren`, no connection yet). With
`GetFirstNoInit`/`GetNextNoInit` instead, tested on 4.8 together with
d8815d6cb0 and 43fd7bce86 and with Heidi's workaround disabled: no crash, node
heights and header scale correctly between 100% and 175% monitors. Open
point as well: `SetNodeHeight` ignores trees with `toReadOnly`, so their node
heights stay unscaled.

No local patch: Heidi keeps its workaround in
`TExtForm.FixTreeFontsOnDPIChange` (`source/extra_controls.pas`, recalculates
`DefaultNodeHeight`, resets `NodeHeight` of all initialized nodes, syncs the
header font). When upgrading Lazarus: check whether the release contains
405b441432 with the NoInit iteration; if so, test removing the workaround.

Performance (measured 2026-11-14, Lazarus 4.8, Win64, 20 columns): the DPI
change itself is O(n) already without any NodeHeight fix, about 120 ms per
1 mio nodes. Cause: `TVTHeader.AutoAdjustLayout` sets `col.Width` per column
→ `TVirtualTreeColumn.SetWidth` → `TBaseVirtualTree.DoColumnResize`, which
walks all nodes just to reset `vsHeightMeasured` on multiline nodes, so one
full traversal per column. `GetFirstInitialized`/`GetNextInitialized` also
visit every node, so limiting a NodeHeight reset to initialized nodes saves
almost nothing. Resetting `NodeHeight` of all nodes costs about 150 ms per
1 mio nodes. Possible upstream improvement: set the column widths inside
`Columns.BeginUpdate`/`EndUpdate` and call `DoColumnResize` once, or skip the
loop when `toMultiline` is off.

## Open item: VT header font PPI (issue #2413)

`TVTHeader.Font` is a TPersistent font that neither LCL DPI scaling nor
`TVTHeader.ChangeScale` keeps at the monitor PPI (startup on high-DPI and
lazily created frames affected). Heidi works this around in
`TExtForm.FixTreeFontsOnDPIChange` (`source/extra_controls.pas`: sets
`VT.Header.Font.PixelsPerInch/Height`), the render side is covered by 0011's
header hunk. A VT-side fix attempt (flipping `TVTHeader.ParentFont` default to
True) failed on 4.8: the CM_PARENTFONTCHANGED forward in the tree is guarded
by `not csLoading`, so the header font never resyncs during startup scaling;
that guard's purpose is unanalyzed.

When upgrading to Lazarus 5.0: re-check whether the header font still renders
unscaled at startup on high-DPI monitors (local dpi-test program, lazy-frame
repro via unit2). If
still broken, create a new patch (e.g. `0014-virtualtreeview-header-parentfont`,
header font sync incl. removing the csLoading guard) and then drop the
`VT.Header.Font.*` lines from `TExtForm.FixTreeFontsOnDPIChange` so the
concern lives in one place only.
