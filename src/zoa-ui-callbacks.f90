! zoa-ui-callbacks.f90
!
! Lightweight callback hooks that let core computation code notify the GUI
! without depending on GTK at compile time.
!
! Pattern mirrors zoa-output.f90: the GUI registers real implementations at
! startup (in zzhandlers.f90 activate()); in headless mode the defaults are
! no-ops and nothing breaks.
!
! Usage in core code:
!   use zoa_ui_callbacks, only: notify_replot, notify_refresh_status, &
!                                notify_close_all_tabs
!   call notify_replot()
!   call notify_close_all_tabs("Opening new lens — all plots will be closed.")

module zoa_ui_callbacks
  use plot_setting_manager, only: zoaplot_setting_manager
  implicit none
  private
  public :: notify_replot, notify_refresh_status, notify_close_all_tabs
  public :: notify_replot_flush
  public :: notify_refresh_sysconfig, zoa_set_refresh_sysconfig_callback
  public :: notify_refresh_optimizer, zoa_set_refresh_optimizer_callback
  public :: zoa_set_replot_callback, zoa_set_refresh_status_callback, &
            zoa_set_close_all_tabs_callback, zoa_set_replot_flush_callback
  ! notify_show_optimizer_ui, notify_show_editor_ui, notify_show_sysconfig_ui:
  ! not needed — those subroutines call the UI modules directly (no cycle after
  ! moving my_window to global_widgets and removing use handlers from those modules)
  public :: notify_show_macro_ui, zoa_set_show_macro_ui_callback
  public :: query_confirm, zoa_set_query_confirm_callback
  public :: query_yes_no, zoa_set_query_yes_no_callback
  public :: notify_write_tab_state, zoa_set_write_tab_state_callback
  public :: query_existing_plot, zoa_set_query_existing_plot_callback
  public :: query_save_file, zoa_set_query_save_file_callback
  public :: notify_save_zin, zoa_set_save_zin_callback
  public :: notify_load_zin, zoa_set_load_zin_callback
  public :: notify_export_png, zoa_set_export_png_callback
  public :: notify_plot_size, zoa_set_plot_size_callback

  ! Abstract interfaces so procedure pointers have explicit types
  abstract interface
    subroutine replot_iface()
    end subroutine

    subroutine refresh_status_iface()
    end subroutine

    subroutine close_tabs_iface(msg)
      character(len=*), intent(in) :: msg
    end subroutine

    subroutine show_macro_ui_iface()
    end subroutine

    subroutine query_confirm_iface(message, title, confirmed)
      character(len=*), intent(in) :: message, title
      logical, intent(out) :: confirmed
    end subroutine

    subroutine query_yes_no_iface(message, title, yes)
      character(len=*), intent(in) :: message, title
      logical, intent(out) :: yes
    end subroutine

    subroutine write_tab_state_iface(fID)
      integer, intent(in) :: fID
    end subroutine

    subroutine query_existing_plot_iface(plot_code, plot_num, psm, found)
      import zoaplot_setting_manager
      integer, intent(in) :: plot_code, plot_num
      type(zoaplot_setting_manager), intent(out) :: psm
      logical, intent(out) :: found
    end subroutine

    subroutine query_save_file_iface(filename, dir, default_dir, filter, title, selected)
      character(len=*), intent(inout) :: filename
      character(len=*), intent(out)   :: dir
      character(len=*), intent(in)    :: default_dir, filter, title
      logical, intent(out) :: selected
    end subroutine

    subroutine save_zin_iface(path)
      character(len=*), intent(in) :: path
    end subroutine

    subroutine export_png_iface(path)
      character(len=*), intent(in) :: path
    end subroutine

    ! PLTSIZE on the active plot tab: mode 'SET' (w x h), 'AUTO' or '?'.
    subroutine plot_size_iface(mode, w, h)
      character(len=*), intent(in) :: mode
      integer, intent(in) :: w, h
    end subroutine

    subroutine load_zin_iface(path)
      character(len=*), intent(in) :: path
    end subroutine
  end interface

  procedure(replot_iface),              pointer :: replot_cb             => null()
  procedure(refresh_status_iface),      pointer :: refresh_status_cb     => null()
  procedure(refresh_status_iface),      pointer :: refresh_sysconfig_cb  => null()
  procedure(refresh_status_iface),      pointer :: refresh_optimizer_cb  => null()
  procedure(close_tabs_iface),          pointer :: close_tabs_cb         => null()
  procedure(show_macro_ui_iface),       pointer :: show_macro_ui_cb      => null()
  procedure(query_confirm_iface),       pointer :: query_confirm_cb      => null()
  procedure(query_yes_no_iface),        pointer :: query_yes_no_cb       => null()
  procedure(write_tab_state_iface),     pointer :: write_tab_state_cb    => null()
  procedure(query_existing_plot_iface), pointer :: query_existing_plot_cb => null()
  procedure(query_save_file_iface),     pointer :: query_save_file_cb    => null()
  procedure(save_zin_iface),            pointer :: save_zin_cb           => null()
  procedure(load_zin_iface),            pointer :: load_zin_cb           => null()
  procedure(export_png_iface),          pointer :: export_png_cb         => null()
  procedure(plot_size_iface),           pointer :: plot_size_cb          => null()
  ! Flush any deferred replot NOW. Used by GUI callbacks (e.g. the lens editor)
  ! that modify the lens but do not go through name_enter, which is the only other
  ! place a deferred replot is drained. Safe to call only at a top-level GUI
  ! callback (after the modifying command has fully returned to CMD level).
  procedure(replot_iface),              pointer :: replot_flush_cb       => null()

contains

  subroutine zoa_set_replot_callback(cb)
    procedure(replot_iface) :: cb
    replot_cb => cb
  end subroutine

  subroutine zoa_set_replot_flush_callback(cb)
    procedure(replot_iface) :: cb
    replot_flush_cb => cb
  end subroutine

  ! Trigger an immediate drain of any deferred replot (no-op if none pending or
  ! if no handler is registered, e.g. headless).
  subroutine notify_replot_flush()
    if (associated(replot_flush_cb)) call replot_flush_cb()
  end subroutine

  subroutine zoa_set_refresh_status_callback(cb)
    procedure(refresh_status_iface) :: cb
    refresh_status_cb => cb
  end subroutine

  ! The Optimizer window's refresh (set by optimizer_ui; a no-op when closed).
  subroutine zoa_set_refresh_optimizer_callback(cb)
    procedure(refresh_status_iface) :: cb
    refresh_optimizer_cb => cb
  end subroutine

  subroutine notify_refresh_optimizer()
    if (associated(refresh_optimizer_cb)) call refresh_optimizer_cb()
  end subroutine

  subroutine zoa_set_refresh_sysconfig_callback(cb)
    procedure(refresh_status_iface) :: cb
    refresh_sysconfig_cb => cb
  end subroutine

  subroutine zoa_set_close_all_tabs_callback(cb)
    procedure(close_tabs_iface) :: cb
    close_tabs_cb => cb
  end subroutine

  subroutine zoa_set_show_macro_ui_callback(cb)
    procedure(show_macro_ui_iface) :: cb
    show_macro_ui_cb => cb
  end subroutine

  subroutine zoa_set_query_confirm_callback(cb)
    procedure(query_confirm_iface) :: cb
    query_confirm_cb => cb
  end subroutine

  subroutine zoa_set_query_yes_no_callback(cb)
    procedure(query_yes_no_iface) :: cb
    query_yes_no_cb => cb
  end subroutine

  subroutine zoa_set_write_tab_state_callback(cb)
    procedure(write_tab_state_iface) :: cb
    write_tab_state_cb => cb
  end subroutine

  subroutine zoa_set_query_existing_plot_callback(cb)
    procedure(query_existing_plot_iface) :: cb
    query_existing_plot_cb => cb
  end subroutine

  subroutine zoa_set_query_save_file_callback(cb)
    procedure(query_save_file_iface) :: cb
    query_save_file_cb => cb
  end subroutine

  subroutine zoa_set_save_zin_callback(cb)
    procedure(save_zin_iface) :: cb
    save_zin_cb => cb
  end subroutine

  subroutine zoa_set_plot_size_callback(cb)
    procedure(plot_size_iface) :: cb
    plot_size_cb => cb
  end subroutine

  subroutine zoa_set_export_png_callback(cb)
    procedure(export_png_iface) :: cb
    export_png_cb => cb
  end subroutine

  subroutine zoa_set_load_zin_callback(cb)
    procedure(load_zin_iface) :: cb
    load_zin_cb => cb
  end subroutine

  ! --- notify/query routines called by core code ---

  subroutine notify_replot()
    if (associated(replot_cb)) call replot_cb()
  end subroutine

  subroutine notify_refresh_status()
    if (associated(refresh_status_cb)) call refresh_status_cb()
  end subroutine

  ! Refresh the System Config panel to reflect a lens/config change made elsewhere.
  subroutine notify_refresh_sysconfig()
    if (associated(refresh_sysconfig_cb)) call refresh_sysconfig_cb()
  end subroutine

  subroutine notify_close_all_tabs(msg)
    character(len=*), intent(in) :: msg
    if (associated(close_tabs_cb)) call close_tabs_cb(msg)
  end subroutine

  subroutine notify_show_macro_ui()
    if (associated(show_macro_ui_cb)) call show_macro_ui_cb()
  end subroutine

  ! query_confirm: default headless behaviour is confirmed=.TRUE. (proceed without prompting)
  subroutine query_confirm(message, title, confirmed)
    character(len=*), intent(in) :: message, title
    logical, intent(out) :: confirmed
    if (associated(query_confirm_cb)) then
      call query_confirm_cb(message, title, confirmed)
    else
      confirmed = .TRUE.
    end if
  end subroutine

  ! query_yes_no: default headless behaviour is yes=.TRUE. (proceed without prompting)
  subroutine query_yes_no(message, title, yes)
    character(len=*), intent(in) :: message, title
    logical, intent(out) :: yes
    if (associated(query_yes_no_cb)) then
      call query_yes_no_cb(message, title, yes)
    else
      yes = .TRUE.
    end if
  end subroutine

  subroutine notify_write_tab_state(fID)
    integer, intent(in) :: fID
    if (associated(write_tab_state_cb)) call write_tab_state_cb(fID)
  end subroutine

  ! query_existing_plot: default headless behaviour is found=.FALSE. (no GUI tabs exist)
  subroutine query_existing_plot(plot_code, plot_num, psm, found)
    integer, intent(in) :: plot_code, plot_num
    type(zoaplot_setting_manager), intent(out) :: psm
    logical, intent(out) :: found
    if (associated(query_existing_plot_cb)) then
      call query_existing_plot_cb(plot_code, plot_num, psm, found)
    else
      found = .FALSE.
    end if
  end subroutine

  ! query_save_file: default headless behaviour is selected=.FALSE. (no file picker)
  subroutine query_save_file(filename, dir, default_dir, filter, title, selected)
    character(len=*), intent(inout) :: filename
    character(len=*), intent(out)   :: dir
    character(len=*), intent(in)    :: default_dir, filter, title
    logical, intent(out) :: selected
    if (associated(query_save_file_cb)) then
      call query_save_file_cb(filename, dir, default_dir, filter, title, selected)
    else
      selected = .FALSE.
    end if
  end subroutine

  ! notify_save_zin: no-op in headless mode (or if GUI has no plots-file hook registered)
  subroutine notify_save_zin(path)
    character(len=*), intent(in) :: path
    if (associated(save_zin_cb)) call save_zin_cb(path)
  end subroutine

  ! notify_export_png: no-op in headless mode (there is no GTK surface to write)
  subroutine notify_export_png(path)
    use zoa_output, only: zoa_emit
    character(len=*), intent(in) :: path
    if (associated(export_png_cb)) then
      call export_png_cb(path)
    else
      call zoa_emit("EXPORTPNG requires the GUI", "red")
    end if
  end subroutine

  ! notify_plot_size: PLTSIZE needs the GUI (headless plots have no tab)
  subroutine notify_plot_size(mode, w, h)
    use zoa_output, only: zoa_emit
    character(len=*), intent(in) :: mode
    integer, intent(in) :: w, h
    if (associated(plot_size_cb)) then
      call plot_size_cb(mode, w, h)
    else
      call zoa_emit("PLTSIZE requires the GUI", "red")
    end if
  end subroutine

  ! notify_load_zin: no-op in headless mode (or if GUI has no plots-file hook registered)
  subroutine notify_load_zin(path)
    character(len=*), intent(in) :: path
    if (associated(load_zin_cb)) call load_zin_cb(path)
  end subroutine

end module zoa_ui_callbacks
