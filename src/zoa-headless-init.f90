! zoa-headless-init.f90
! Headless initialization for Zoa
!
! Initializes the optical engine without GTK.
! Used by the test runner and ZeroMQ server.
! Output goes through zoa_emit (defaults to stdout unless overridden).

module zoa_headless
  implicit none
  private
  public :: zoa_headless_init, ensure_startup_lens

  ! Tracks whether a lens-changing command has been issued since the last flush.
  ! Mirrors the GUI's replot_deferred flag, but for headless mode.
  logical :: lens_dirty = .false.

contains

  ! Called by notify_replot() when a lens-modifying command completes.
  ! Sets the dirty flag so that the next flush call will take a snapshot.
  subroutine headless_notify_replot()
    lens_dirty = .true.
  end subroutine

  ! Called after each processed line (depth==1) to drain pending snapshots.
  ! Mirrors gui_replot_flush in zzhandlers.f90: if dirty, take an undo snapshot.
  subroutine headless_replot_flush()
    use undo_manager, only: undo_snapshot
    use mod_reference_rays, only: refRays
    use zoa_file_handler, only: zoa_file_depth
    use macro_recorder, only: rec_suppress_begin, rec_suppress_end
    if (lens_dirty) then
      lens_dirty = .false.
      call rec_suppress_begin()   ! Zoa's own work, not a recorded command
      call undo_snapshot()
      ! Retrace the per-field reference rays for the new lens (CODE V behaviour),
      ! but only for settled top-level edits -- not for the transient intermediate
      ! states while a lens is being built/loaded line-by-line (zoa_file_depth>0).
      ! populate's inner FOB/RAY do not modify the lens, so re-clear the dirty flag
      ! afterwards to absorb any spurious re-arming.
      if (zoa_file_depth == 0) then
        call refRays%populate()
        lens_dirty = .false.
      end if
      call rec_suppress_end()
    end if
  end subroutine

  subroutine zoa_headless_init()
    use GLOBALS
    use global_widgets
    use kdp_data_types
    use zoa_file_handler, only: getZoaPath, loadPreferences, applyGlassCatalogDirFromPrefs, &
                                writeRootOverride
    use zoa_ui_callbacks, only: zoa_set_replot_callback, zoa_set_replot_flush_callback
    use zoa_output, only: zoa_set_replot_flush_hook
    implicit none

    HEADLESS_MODE = .TRUE.
    zoaVersion = __VERSION

    ! Initialize data structures (mirrors zoamain.F90 lines 52-54)
    curr_lens_data = lens_data()
    sysConfig = sys_config()
    ioConfig = io_config()

    ! Set base path for data files (glass catalogs, etc.)
    basePath = getZoaPath()
    ! A test run writes into its own folder (set before this call), so it
    ! never shares the log or scratch files with the GUI or another test.
    if (len_trim(writeRootOverride) > 0) then
      writePath = writeRootOverride
    else
      writePath = basePath
    end if
    call loadPreferences()

    ! Allocate command history (mirrors zoamain.F90 line 60)
    if (.not. associated(uiSettingCommands)) then
      allocate(uiSettingCommands(500))
    end if

    ! Initialize the optical engine (COMMON blocks, glass catalogs, defaults, commands)
    ! Output during init goes to stdout via zoa_output default handler
    call INITKDP

    ! Override LIBGLA if user has a custom glass catalog directory in preferences
    call applyGlassCatalogDirFromPrefs()

    ! Sync modern data structures with legacy COMMON block state
    call refreshLensDataStruct()

    ! Register headless replot/flush callbacks so that lens-modifying commands
    ! trigger undo snapshots (mirrors GUI's gui_replot / gui_replot_flush in zzhandlers.f90).
    call zoa_set_replot_callback(headless_notify_replot)
    call zoa_set_replot_flush_callback(headless_replot_flush)
    ! Also register the low-level hook used by zoa_file_handler's process_zoa_file
    ! (which cannot use zoa_ui_callbacks directly due to a module cycle).
    call zoa_set_replot_flush_hook(headless_replot_flush)

  end subroutine

  ! Start with the new-lens template (LEN NEW) when startup left no lens --
  ! only the image surface: the GUI with no current-lens autosave (a first
  ! launch, or the Temp folder cleared), and every headless run.  Commands
  ! that index the surfaces (THO, FIO, SPO, FLY, SYSDATA, ...) crashed on
  ! that empty lens.  Call it once the search path is final (the test
  ! runner's comes from the test's folder).
  subroutine ensure_startup_lens()
    use mod_system, only: sys_last_surf
    if (nint(sys_last_surf()) >= 2) return
    call PROCESSILENT('LEN NEW')
    call refreshLensDataStruct()
  end subroutine

end module zoa_headless
