!< INI file class definition.
module finer_file_ini_t
!< INI file class definition.
use finer_backend
use finer_option_t, only : assign_default, option
use finer_section_t, only : section
use penf
use stringifor, only : adjustl, string
use, intrinsic :: iso_fortran_env, only : stdout => output_unit, stderr => error_unit

implicit none
private
public :: file_ini
public :: file_ini_autotest

type :: access_log
  !< Options read through `get`: one key per section/option pair, the section name, achar(0), the option name.
  type(string), allocatable :: keys(:) !< Keys of the options read.
  integer(I4P)              :: n = 0   !< Number of keys stored.
endtype access_log

type :: file_ini
  !< INI file class.
  private
  character(len=:), allocatable, public :: filename              !< File name
  character(1)                          :: opt_sep = DEF_OPT_SEP !< Separator character of option name/value.
  type(section), allocatable            :: sections(:)           !< Sections.
  integer(I4P)                          :: loop_s = 0            !< Index of the section of the running loop over all options.
  type(access_log), pointer             :: reads => null()       !< Options read through get (see unused_options): a pointer, so
                                                                 !< that get, whose self is intent(in), can record a read.
  contains
    ! public methods
    generic               :: add          => add_section, &             !< Add a section.
                                             add_option,  &             !< Add an option to a section (scalar).
                                             add_a_option               !< Add an option to a section (array).
    procedure, pass(self) :: count_values                               !< Count option value(s).
    generic               :: del          => free_option_of_section, &  !< Remove (freeing) an option of a section.
                                             free_section               !< Remove (freeing) a section.
    procedure, pass(self) :: free                                       !< Free dynamic memory destroyng file data.
    generic               :: free_options => free_options_all,        & !< Free all options.
                                             free_options_of_section, & !< Free all options of a section.
                                             free_option_of_section     !< Free an option of a section.
    generic               :: get          => get_option, &              !< Get option value (scalar).
                                             get_a_option               !< Get option value (array).
    procedure, pass(self) :: get_items                                  !< Get list of pairs option name/value.
    procedure, pass(self) :: get_sections_list                          !< Get sections names list.
    procedure, pass(self) :: get_string                                 !< Get option value as an allocatable string.
    procedure, pass(self) :: initialize                                 !< Initialize file.
    procedure, pass(self) :: has_option                                 !< Inquire the presence of an option.
    procedure, pass(self) :: has_section                                !< Inquire the presence of a section.
    generic               :: index        => index_section, &           !< Return the index of a section.
                                             index_option               !< Return the index of an option.
    procedure, pass(self) :: load                                       !< Load file data.
    generic               :: loop         => loop_options_section, &    !< Loop over options of a section.
                                             loop_options               !< Loop over all options.
    procedure, pass(self) :: print        => print_file_ini             !< Pretty printing data.
    procedure, pass(self) :: save         => save_file_ini              !< Save data.
    procedure, pass(self) :: section      => section_file_ini           !< Get section name once provided an index.
    procedure, pass(self) :: sections_number                            !< Return the sections number.
    procedure, pass(self) :: unused_options                             !< Get the options never read through get.
    ! operators overloading
    generic :: assignment(=) => assign_file_ini !< Procedure for section assignment overloading.
    ! private methods
    procedure, private, pass(self) :: add_a_option            !< Add an option to a section (array).
    procedure, private, pass(self) :: add_option              !< Add an option to a section (scalar).
    procedure, private, pass(self) :: add_section             !< Add a section.
    procedure, private, pass(self) :: free_options_all        !< Free all options of all sections.
    procedure, private, pass(self) :: free_options_of_section !< Free all options of a section.
    procedure, private, pass(self) :: free_option_of_section  !< Free an option of a section.
    procedure, private, pass(self) :: free_section            !< Free a section.
    procedure, private, pass(self) :: get_a_option            !< Get option value (array).
    procedure, private, pass(self) :: get_option              !< Get option value (scalar).
    procedure, private, pass(self) :: index_option            !< Return the index of an option.
    procedure, private, pass(self) :: index_section           !< Return the index of a section.
    procedure, private, pass(self) :: is_global               !< Inquire if a section is the global (unnamed) one.
    procedure, private, pass(self) :: loop_options            !< Loop over all options.
    procedure, private, pass(self) :: loop_options_section    !< Loop over options of a section.
    procedure, private, pass(self) :: mark_read               !< Record that an option has been read.
    procedure, private, pass(self) :: parse                   !< Parse file data.
    ! assignments
    procedure, private, pass(lhs) :: assign_file_ini !< Assignment overloading.
endtype file_ini

contains
  ! public methods
  elemental function count_values(self, delimiter, section_name, option_name) result(Nv)
  !< Get the number of values of option into section data.
  class(file_ini),        intent(in) :: self         !< File data.
  character(*), optional, intent(in) :: delimiter    !< Delimiter used for separating values.
  character(*),           intent(in) :: section_name !< Section name.
  character(*),           intent(in) :: option_name  !< Option name.
  integer(I4P)                       :: Nv           !< Number of values.
  character(len=:), allocatable      :: dlm          !< Dummy string for delimiter handling.
  integer(I4P)                       :: s            !< Counter.

  Nv = 0
  if (allocated(self%sections)) then
    dlm = ' ' ; if (present(delimiter)) dlm = delimiter
    do s=1, size(self%sections, dim=1)
      if (self%sections(s) == trim(adjustl(section_name))) then
        Nv = self%sections(s)%count_values(delimiter=dlm, option_name=option_name)
        exit
      endif
    enddo
  endif
  endfunction count_values

  elemental subroutine free(self)
  !< Free dynamic memory.
  class(file_ini), intent(inout) :: self !< File data.

  if (allocated(self%filename)) deallocate(self%filename)
  if (allocated(self%sections)) then
    call self%sections%free
    deallocate(self%sections)
  endif
  if (associated(self%reads)) deallocate(self%reads)
  self%loop_s = 0
  self%opt_sep = def_opt_sep
  endsubroutine free

  pure subroutine get_items(self, items)
  !< Get list of pairs option name/value.
  class(file_ini),               intent(in)  :: self       !< File data.
  character(len=:), allocatable, intent(out) :: items(:,:) !< Items, list of pairs option name/value for all options [1:No,1:2].
  character(len=:), allocatable              :: pairs(:)   !< Option name/values pairs.
  integer(I4P)                               :: mx_chars   !< Maximum number of chars into name/value within all options.
  integer(I4P)                               :: o          !< Counter.
  integer(I4P)                               :: s          !< Counter.
  integer(I4P)                               :: No         !< Counter.

  mx_chars = MinI4P
  if (allocated(self%sections)) then
    No = 0
    do s=1, size(self%sections, dim=1)
      if (self%sections(s)%has_options()) then
        mx_chars = max(mx_chars, self%sections(s)%max_chars_len())
        No = No + self%sections(s)%options_number()
      endif
    enddo
    if ((mx_chars > 0).and.(No > 0)) then
      allocate(character(mx_chars):: items(1:No, 1:2))
      No = 0
      do s=1, size(self%sections, dim=1)
        if (self%sections(s)%has_options()) then
          do o=1, self%sections(s)%options_number()
            No = No + 1
            call self%sections(s)%option_pairs(option_index=o, pairs=pairs)
            items(No, 1) = pairs(1)
            items(No, 2) = pairs(2)
          enddo
        endif
      enddo
    endif
  endif
  endsubroutine get_items

  pure subroutine get_sections_list(self, list)
  !< Get sections names list.
  class(file_ini),               intent(in)  :: self    !< File data.
  character(len=:), allocatable, intent(out) :: list(:) !< Sections names list.
  integer                                    :: max_len !< Max length of section name.
  integer                                    :: s       !< Counter.

  if (allocated(self%sections)) then
    max_len = MinI_P
    do s=1, self%sections_number()
      max_len = max(max_len, len(self%sections(s)%name()))
    enddo
    if (self%sections_number()>0) then ! the name of the global section has zero length
      allocate(character(len=max(max_len, 0)) :: list(1:self%sections_number()))
      do s=1, self%sections_number()
        list(s) = self%sections(s)%name()
      enddo
    endif
  endif
  endsubroutine get_sections_list

  subroutine get_string(self, section_name, option_name, val, error, default)
  !< Get option value as an allocatable string.
  !<
  !< `val` is (re)allocated with the length of the option value: it does not need to be allocated before the call.
  !<
  !< If the option cannot be got (missing section, missing option or option without value) an error is returned and `val` is
  !< set to `default`, if passed, otherwise it is left unchanged.
  !<
  !<```fortran
  !< type(file_ini)                :: fini
  !< character(len=:), allocatable :: string
  !< call fini%get_string(section_name='section-1', option_name='option-1', val=string)
  !<```
  class(file_ini),               intent(in)            :: self         !< File data.
  character(*),                  intent(in)            :: section_name !< Section name.
  character(*),                  intent(in)            :: option_name  !< Option name.
  character(len=:), allocatable, intent(inout)         :: val          !< Value.
  integer(I4P),                  intent(out), optional :: error        !< Error code.
  character(*),                  intent(in),  optional :: default      !< Default value, used if the option cannot be got.
  integer(I4P)                                         :: errd         !< Error code.
  integer(I4P)                                         :: s            !< Counter.

  errd = ERR_OPTION
  s = self%index(section_name=section_name)
  if (s > 0) then
    call self%sections(s)%get_string(option_name=option_name, val=val, error=errd)
    call self%mark_read(section_index=s, option_name=option_name)
  endif
  if (errd /= 0 .and. present(default)) val = default
  if (present(error)) error = errd
  endsubroutine get_string

  function has_option(self, option_name, section_name) result(pres)
  !< Inquire the presence of (at least one) option with the name passed.
  !<
  !< Optional, the first matching section name is returned.
  !<
  !< @note All sections are searched and the first occurence is returned.
  class(file_ini),        intent(in)    :: self         !< File data.
  character(*),           intent(in)    :: option_name  !< Option name.
  character(*), optional, intent(inout) :: section_name !< Section name.
  logical                               :: pres         !< Inquiring flag.
  integer(I4P)                          :: s            !< Counter.

  pres = .false.
  if (allocated(self%sections)) then
    do s=1, size(self%sections, dim=1)
      pres = (self%sections(s)%index(option_name=option_name)>0)
      if (pres) then
        if (present(section_name)) section_name = self%sections(s)%name()
        exit
      endif
    enddo
  endif
  endfunction has_option

  elemental function has_section(self, section_name) result(pres)
  !< Inquire the presence of (at least one) section with the name passed.
  class(file_ini), intent(in) :: self         !< File data.
  character(*),    intent(in) :: section_name !< Section name.
  logical                     :: pres         !< Inquiring flag.

  pres = (self%index(section_name=section_name)>0)
  endfunction has_section

  elemental subroutine initialize(self, filename)
  !< Initialize file.
  class(file_ini), intent(inout)         :: self     !< File data.
  character(*),    intent(in),  optional :: filename !< File name.

  call self%free
  if (present(filename)) self%filename = trim(adjustl(filename))
  endsubroutine initialize

  subroutine load(self, separator, filename, source, error)
  !< Get file data from a file or a source string.
  !<
  !<### Usage
  !<
  !<##### Loading from a file
  !<```bash
  !<type(file_ini):: fini
  !<call fini%load(filename='path_to_my_file.ini')
  !<```
  !<
  !<##### Loading from a source string
  !<```bash
  !<type(file_ini):: fini
  !<call fini%load(source='[section-1] option-1=one [section-2] option-2=due')
  !<```
  class(file_ini), intent(inout)         :: self      !< File data.
  character(1),    intent(in),  optional :: separator !< Separator of options name/value.
  character(*),    intent(in),  optional :: filename  !< File name.
  character(*),    intent(in),  optional :: source    !< File source contents.
  integer(I4P),    intent(out), optional :: error     !< Error code.
  integer(I4P)                           :: errd      !< Error code.
  type(string)                           :: source_   !< File source contents, local variable.

  errd = ERR_SOURCE_MISSING
  if (present(separator)) self%opt_sep = separator
  if (present(filename)) then
    self%filename = trim(adjustl(filename))
    call source_%read_file(file=self%filename, iostat=errd)
  elseif (present(source)) then
    source_ = source
    errd = 0
  elseif (allocated(self%filename)) then
    call source_%read_file(file=self%filename, iostat=errd)
  endif
  if (errd <= 0) call self%parse(source=source_, error=errd)
  if (present(error)) error = errd
  endsubroutine load

  subroutine print_file_ini(self, unit, pref, retain_comments, iostat, iomsg)
  !< Print data with a pretty format.
  class(file_ini),        intent(in)  :: self            !< File data.
  integer(I4P),           intent(in)  :: unit            !< Logic unit.
  character(*), optional, intent(in)  :: pref            !< Prefixing string.
  logical,      optional, intent(in)  :: retain_comments !< Flag for retaining eventual comments.
  integer(I4P), optional, intent(out) :: iostat          !< IO error.
  character(*), optional, intent(out) :: iomsg           !< IO error message.
  character(len=:), allocatable       :: prefd           !< Prefixing string.
  logical                             :: rt_comm         !< Flag for retaining eventual comments.
  integer(I4P)                        :: iostatd         !< IO error.
  character(500)                      :: iomsgd          !< Temporary variable for IO error message.
  integer(I4P)                        :: s               !< Counter.

  prefd = '' ; if (present(pref)) prefd = pref
  rt_comm = .false. ; if (present(retain_comments)) rt_comm = retain_comments
  iostatd = 0 ; iomsgd = ''
  if (allocated(self%sections)) then
    do s=1, size(self%sections, dim=1)
      call self%sections(s)%print(pref=prefd, iostat=iostatd, iomsg=iomsgd, unit=unit, retain_comments=rt_comm, &
                                  header=.not.self%is_global(s))
      if (iostatd /= 0) exit ! keep the first error
    enddo
  endif
  if (present(iostat)) iostat = iostatd
  if (present(iomsg))  iomsg  = iomsgd
  endsubroutine print_file_ini

  subroutine save_file_ini(self, retain_comments, iostat, iomsg, filename)
  !< Save data.
  !<
  !< `iostat` is the status of the first operation (open, write or close) that failed, 0 if none did. Without a file name
  !< (neither passed nor set before) nothing is written and `iostat` is `ERR_SOURCE_MISSING`. Without sections nothing is
  !< written (the file is neither created nor truncated) and `iostat` is 0.
  class(file_ini),        intent(inout) :: self            !< File data.
  logical,      optional, intent(in)    :: retain_comments !< Flag for retaining eventual comments.
  integer(I4P), optional, intent(out)   :: iostat          !< IO error.
  character(*), optional, intent(out)   :: iomsg           !< IO error message.
  character(*), optional, intent(in)    :: filename        !< File name.
  logical                               :: rt_comm         !< Flag for retaining eventual comments.
  integer(I4P)                          :: unit            !< Logic unit.
  integer(I4P)                          :: iostatd         !< IO error.
  character(500)                        :: iomsgd          !< Temporary variable for IO error message.
  integer(I4P)                          :: s               !< Counter.

  rt_comm = .false. ; if (present(retain_comments)) rt_comm = retain_comments
  iostatd = 0 ; iomsgd = ''
  if (present(filename)) self%filename = filename
  if (.not.allocated(self%filename)) then
    iostatd = ERR_SOURCE_MISSING
    iomsgd = 'file_ini%save: no file name'
  elseif (allocated(self%sections)) then
    open(newunit=unit, file=self%filename, action='WRITE', iostat=iostatd, iomsg=iomsgd)
    if (iostatd == 0) then
      do s=1, size(self%sections, dim=1)
        call self%sections(s)%save(iostat=iostatd, iomsg=iomsgd, unit=unit, retain_comments=rt_comm, &
                                   header=.not.self%is_global(s))
        if (iostatd /= 0) exit ! keep the first error
      enddo
      if (iostatd == 0) then
        close(unit=unit, iostat=iostatd, iomsg=iomsgd)
      else
        close(unit=unit) ! the write error is the one reported
      endif
    endif
  endif
  if (present(iostat)) iostat = iostatd
  if (present(iomsg))  iomsg  = iomsgd
  endsubroutine save_file_ini

  pure function section_file_ini(self, section_index) result(sname)
  !< Get section name once an index (valid) is provided.
  class(file_ini), intent(in)   :: self          !< File data.
  integer(I4P),    intent(in)   :: section_index !< Section index.
  character(len=:), allocatable :: sname         !< Section name.

  if (allocated(self%sections)) then
    if ((section_index >= lbound(self%sections, dim=1)).and.(section_index <= ubound(self%sections, dim=1))) then
      sname = self%sections(section_index)%name()
    endif
  endif
  endfunction section_file_ini

  elemental function sections_number(self)
  !< Return the sections number.
  class(file_ini), intent(in) :: self            !< File data.
  integer(I4P)                :: sections_number !< Sections number.

  sections_number = 0
  if (allocated(self%sections)) sections_number = size(self%sections, dim=1)
  endfunction sections_number

  subroutine unused_options(self, items)
  !< Get the options never read through `get` (or `get_string`) since the file was loaded.
  !<
  !< `items(o, 1)` is the section name (empty for the global section) and `items(o, 2)` the option name, in file order; no
  !< unused option gives `size(items, dim=1) == 0`. An option counts as read once `get` has been called on it, even if its
  !< value did not convert to the type asked for. Options of a duplicated section are matched by name, so they count as
  !< read when the same option of the first section with that name was read (the one `get` returns).
  !<
  !<```fortran
  !< type(file_ini)                :: fini
  !< character(len=:), allocatable :: items(:,:)
  !< integer                       :: o
  !< call fini%load(source='[s] used = 1'//new_line('a')//'typo = 2')
  !< call fini%get(section_name='s', option_name='used', val=o)
  !< call fini%unused_options(items=items)
  !< print '(A)', trim(items(1, 1))//'.'//trim(items(1, 2))
  !<```
  class(file_ini),               intent(in)  :: self       !< File data.
  character(len=:), allocatable, intent(out) :: items(:,:) !< Unused options, pairs section name/option name [1:No,1:2].
  character(len=:), allocatable              :: pairs(:)   !< Option name/values pairs.
  integer(I4P)                               :: mx_chars   !< Longest section or option name.
  integer(I4P)                               :: No         !< Number of unused options.
  integer(I4P)                               :: pass       !< 1: count and measure, 2: fill.
  integer(I4P)                               :: o          !< Counter.
  integer(I4P)                               :: s          !< Counter.

  mx_chars = 1
  No = 0
  do pass=1, 2
    if (pass == 2) allocate(character(mx_chars) :: items(1:No, 1:2))
    No = 0
    if (.not.allocated(self%sections)) cycle
    do s=1, size(self%sections, dim=1)
      if (.not.self%sections(s)%has_options()) cycle
      do o=1, self%sections(s)%options_number()
        call self%sections(s)%option_pairs(option_index=o, pairs=pairs)
        if (was_read(self%sections(s)%name()//achar(0)//trim(adjustl(pairs(1))))) cycle
        No = No + 1
        if (pass == 1) then
          mx_chars = max(mx_chars, len(self%sections(s)%name()), len_trim(adjustl(pairs(1))))
        else
          items(No, 1) = self%sections(s)%name()
          items(No, 2) = trim(adjustl(pairs(1)))
        endif
      enddo
    enddo
  enddo
  contains
    logical function was_read(key)
    !< True if the key is in the access log.
    character(*), intent(in) :: key !< Section name, achar(0), option name.
    integer(I4P)             :: k   !< Counter.

    was_read = .false.
    if (.not.associated(self%reads)) return
    do k=1, self%reads%n
      if (self%reads%keys(k) == key) then
        was_read = .true.
        return
      endif
    enddo
    endfunction was_read
  endsubroutine unused_options

  ! private methods
  pure subroutine add_a_option(self, error, section_name, option_name, val)
  !< Add an option (with array value).
  !<
  !< If the option already exists, its value is updated.
  class(file_ini),        intent(inout) :: self         !< File data.
  integer(I4P), optional, intent(out)   :: error        !< Error code.
  character(*),           intent(in)    :: section_name !< Section name.
  character(*),           intent(in)    :: option_name  !< Option name.
  class(*),               intent(in)    :: val(1:)      !< Option value.
  integer(I4P)                          :: errd         !< Error code.
  integer(I4P)                          :: s            !< Counter.

  call self%add(section_name=section_name, error=errd)
  if (errd==0) then
    errd = err_section
    s = self%index(section_name=section_name) ! the name is normalised as add_section stores it
    if (s > 0) call self%sections(s)%add(error=errd, option_name=option_name, val=val)
  endif
  if (present(error)) error = errd
  endsubroutine add_a_option

  pure subroutine add_option(self, error, section_name, option_name, val)
  !< Add an option (with scalar value).
  !<
  !< If the option already exists, its value is updated.
  class(file_ini),        intent(inout) :: self         !< File data.
  integer(I4P), optional, intent(out)   :: error        !< Error code.
  character(*),           intent(in)    :: section_name !< Section name.
  character(*),           intent(in)    :: option_name  !< Option name.
  class(*),               intent(in)    :: val          !< Option value.
  integer(I4P)                          :: errd         !< Error code.
  integer(I4P)                          :: s            !< Counter.

  call self%add(section_name=section_name, error=errd)
  if (errd==0) then
    errd = err_section
    s = self%index(section_name=section_name) ! the name is normalised as add_section stores it
    if (s > 0) call self%sections(s)%add(error=errd, option_name=option_name, val=val)
  endif
  if (present(error)) error = errd
  endsubroutine add_option

  pure subroutine add_section(self, error, section_name)
  !< Add a section.
  !<
  !< If the section already exists, it is left unchanged.
  !<
  !< The section with an empty name is the global one, containing the options not belonging to any named section: it is
  !< always the first section, being saved (without header) before all the others.
  class(file_ini),        intent(inout) :: self         !< File data.
  integer(I4P), optional, intent(out)   :: error        !< Error code.
  character(*),           intent(in)    :: section_name !< Section name.
  type(section), allocatable            :: sections(:)  !< Temporary sections array.
  integer(I4P)                          :: errd         !< Error code.

  errd = err_section
  if (allocated(self%sections)) then
    if (self%index(section_name=section_name)==0) then
      ! section not present
      allocate(sections(1:size(self%sections, dim=1)+1))
      if (len_trim(section_name)==0) then
        ! global section, it must be the first
        sections(1) = section(section_name='')
        sections(2:) = self%sections
      else
        sections(1:size(self%sections, dim=1)) = self%sections
        sections(size(self%sections, dim=1)+1) = section(section_name=trim(adjustl(section_name)))
      endif
      call move_alloc(sections, self%sections)
    endif
  else
    allocate(self%sections(1:1))
    self%sections(1) = section(section_name=trim(adjustl(section_name)))
  endif
  if (self%index(section_name=section_name)>0) errd = 0
  if (present(error)) error = errd
  endsubroutine add_section

  elemental subroutine free_options_all(self)
  !< Free all options of all sections.
  class(file_ini), intent(inout):: self !< File data.

  if (allocated(self%sections)) call self%sections%free_options
  endsubroutine free_options_all

  elemental subroutine free_option_of_section(self, section_name, option_name)
  !< Free all options of a section.
  class(file_ini), intent(inout) :: self         !< File data.
  character(*),    intent(in)    :: section_name !< Section name.
  character(*),    intent(in)    :: option_name  !< Option  name.
  integer(I4P)                   :: s            !< Counter.

  s = self%index(section_name=section_name)
  if (s>0) call self%sections(s)%free_option(option_name=option_name)
  endsubroutine free_option_of_section

  elemental subroutine free_options_of_section(self, section_name)
  !< Free all options of a section.
  class(file_ini), intent(inout) :: self         !< File data.
  character(*),    intent(in)    :: section_name !< Section name.
  integer(I4P)                   :: s            !< Counter.

  s = self%index(section_name=section_name)
  if (s > 0) call self%sections(s)%free_options
  endsubroutine free_options_of_section

  elemental subroutine free_section(self, section_name)
  !< Free all options of a section.
  class(file_ini), intent(inout) :: self         !< File data.
  character(*),    intent(in)    :: section_name !< Section name.
  type(section), allocatable     :: sections(:)  !< Temporary sections array.
  integer(I4P)                   :: s            !< Counter.

  s = self%index(section_name=section_name)
  if (s>0) then
    allocate(sections(1:size(self%sections, dim=1)-1))
    if (s==1) then
      sections = self%sections(2:)
    elseif (s==size(self%sections, dim=1)) then
      sections = self%sections(:s-1)
    else
      sections(:s-1) = self%sections(:s-1)
      sections(s:  ) = self%sections(s+1:)
    endif
    call move_alloc(sections, self%sections)
  endif
  endsubroutine free_section

  subroutine get_a_option(self, section_name, option_name, val, delimiter, error, default)
  !< Get option value (array)
  !<
  !< If the option cannot be got (missing section, missing option, values that cannot be converted to the type of `val` or
  !< that `val` cannot hold) an error is returned and `val` is set to `default`, if passed, otherwise it is left unchanged.
  !< `default` must have the same size of `val` and a type that can be assigned to it, otherwise it is ignored.
  class(file_ini), intent(in)            :: self         !< File data.
  character(*),    intent(in)            :: section_name !< Section name.
  character(*),    intent(in)            :: option_name  !< Option name.
  class(*),        intent(inout)         :: val(1:)      !< Value.
  character(*),    intent(in),  optional :: delimiter    !< Delimiter used for separating values.
  integer(I4P),    intent(out), optional :: error        !< Error code.
  class(*),        intent(in),  optional :: default(1:)  !< Default value, used if the option cannot be got.
  character(len=:), allocatable          :: dlm          !< Dummy string for delimiter handling.
  integer(I4P)                           :: errd         !< Error code.
  integer(I4P)                           :: errdef       !< Error code of default value assignment.
  integer(I4P)                           :: s            !< Counter.
  integer(I4P)                           :: v            !< Counter.

  errd = ERR_OPTION
  dlm = ' ' ; if (present(delimiter)) dlm = delimiter
  if (allocated(self%sections)) then
    do s=1, size(self%sections, dim=1)
      if (self%sections(s) == trim(adjustl(section_name))) then
        call self%sections(s)%get(delimiter=dlm, error=errd, option_name=option_name, val=val)
        call self%mark_read(section_index=s, option_name=option_name)
        exit
      endif
    enddo
  endif
  if (errd /= 0 .and. present(default)) then
    if (size(default, dim=1) == size(val, dim=1)) then
      do v=1, size(val, dim=1)
        call assign_default(val=val(v), default=default(v), error=errdef)
        if (errdef /= 0) exit
      enddo
    endif
  endif
  if (present(error)) error = errd
  endsubroutine get_a_option

  subroutine get_option(self, section_name, option_name, val, error, default)
  !< Get option value (scalar).
  !<
  !< If the option cannot be got (missing section, missing option or value that cannot be converted to the type of `val`) an
  !< error is returned and `val` is set to `default`, if passed, otherwise it is left unchanged. `default` must have a type
  !< that can be assigned to `val`, otherwise it is ignored.
  class(file_ini), intent(in)            :: self         !< File data.
  character(*),    intent(in)            :: section_name !< Section name.
  character(*),    intent(in)            :: option_name  !< Option name.
  class(*),        intent(inout)         :: val          !< Value.
  integer(I4P),    intent(out), optional :: error        !< Error code.
  class(*),        intent(in),  optional :: default      !< Default value, used if the option cannot be got.
  integer(I4P)                           :: errd         !< Error code.
  integer(I4P)                           :: errdef       !< Error code of default value assignment.
  integer(I4P)                           :: s            !< Counter.

  errd = ERR_OPTION
  if (allocated(self%sections)) then
    do s=1, size(self%sections, dim=1)
      if (self%sections(s) == trim(adjustl(section_name))) then
        call self%sections(s)%get(error=errd, option_name=option_name, val=val)
        call self%mark_read(section_index=s, option_name=option_name)
        exit
      endif
    enddo
  endif
  if (errd /= 0 .and. present(default)) call assign_default(val=val, default=default, error=errdef)
  if (present(error)) error = errd
  endsubroutine get_option

  subroutine mark_read(self, section_index, option_name)
  !< Record in the access log that an option of a section has been read (nothing when the option is not in the section).
  !<
  !< `self` is intent(in), as in `get`: the log is the target of a pointer component, which `get` may update.
  class(file_ini), intent(in)   :: self          !< File data.
  integer(I4P),    intent(in)   :: section_index !< Index of the section.
  character(*),    intent(in)   :: option_name   !< Option name.
  character(len=:), allocatable :: key           !< Section name, achar(0), option name.
  type(string), allocatable     :: grown(:)      !< Log keys, enlarged.
  type(access_log), pointer     :: reads         !< The log (an alias: ifx up to 2026.1 refuses move_alloc into it
                                                 !< through `self`, intent(in), although its target may be defined).
  integer(I4P)                  :: k             !< Counter.

  if (.not.associated(self%reads)) return
  if (self%sections(section_index)%index(option_name=trim(adjustl(option_name))) <= 0) return
  key = self%sections(section_index)%name()//achar(0)//trim(adjustl(option_name))
  do k=1, self%reads%n
    if (self%reads%keys(k) == key) return
  enddo
  reads => self%reads
  if (.not.allocated(reads%keys)) allocate(reads%keys(1:16))
  if (reads%n == size(reads%keys, dim=1)) then
    allocate(grown(1:2*reads%n))
    grown(1:reads%n) = reads%keys(1:reads%n)
    call move_alloc(from=grown, to=reads%keys)
  endif
  reads%n = reads%n + 1
  reads%keys(reads%n) = key
  endsubroutine mark_read

  elemental function index_option(self, back, section_name, option_name) result(ind)
  !< Return the index of the option (inside a  section) matching the name(s) passed.
  !<
  !< @note The matching index returned is the first found if *back* is not passed or if *back=.false.*. On the contrary the last
  !< found is returned if *back=.true.*.
  class(file_ini),   intent(in) :: self         !< File data.
  logical, optional, intent(in) :: back         !< If back appears with the value true, the last matching index is returned.
  character(*),      intent(in) :: option_name  !< Option  name.
  character(*),      intent(in) :: section_name !< Section name.
  integer(I4P)                  :: ind          !< Index of searched section.
  logical                       :: backd        !< Dummy back flag.
  integer(I4P)                  :: s            !< Counter.

  ind = 0
  if (allocated(self%sections)) then
    backd = .false. ; if (present(back)) backd = back
    s = self%index(section_name=section_name, back=backd)
    if (s>0) then
      ind = self%sections(s)%index(option_name=option_name, back=backd)
    endif
  endif
  endfunction index_option

  elemental function index_section(self, back, section_name) result(ind)
  !< Return the index of the section matching the name passed.
  !<
  !< @note The matching index returned is the first found if *back* is not passed or if *back=.false.*. On the contrary the last
  !< found is returned if *back=.true.*.
  class(file_ini),   intent(IN) :: self         !< File data.
  logical, optional, intent(IN) :: back         !< If back appears with the value true, the last matching index is returned.
  character(*),      intent(IN) :: section_name !< Section name.
  integer(I4P)                  :: ind          !< Index of searched section.
  logical                       :: backd        !< Dummy back flag.
  integer(I4P)                  :: s            !< Counter.

  ind = 0
  if (allocated(self%sections)) then
    backd = .false. ; if (present(back)) backd = back
    if (backd) then
      do s=size(self%sections, dim=1), 1,-1
        if (self%sections(s) == trim(adjustl(section_name))) then
          ind = s
          exit
        endif
      enddo
    else
      do s=1, size(self%sections, dim=1)
        if (self%sections(s) == trim(adjustl(section_name))) then
          ind = s
          exit
        endif
      enddo
    endif
  endif
  endfunction index_section

  elemental function is_global(self, section_index)
  !< Inquire if a section is the global (unnamed) one, namely the first section if it has an empty name.
  !<
  !< The global section contains the options defined before the first section header: it is saved without header.
  class(file_ini), intent(in) :: self          !< File data.
  integer(I4P),    intent(in) :: section_index !< Section index.
  logical                     :: is_global     !< Inquire result.

  is_global = .false.
  if (allocated(self%sections).and.section_index==1) is_global = len(self%sections(1)%name())==0
  endfunction is_global

  function loop_options_section(self, section_name, option_pairs) result(again)
  !< Loop returning option name/value defined into section.
  !<
  !< The state of the loop is stored into the file data, thus loops over different sections (or different files) do not
  !< interfere. A loop must be completed (until false is returned) before starting a new one over the same section.
  class(file_ini),               intent(inout) :: self            !< File data.
  character(*),                  intent(in)    :: section_name    !< Section name.
  character(len=:), allocatable, intent(out)   :: option_pairs(:) !< Pairs option name/value [1:2].
  logical                                      :: again           !< Flag continuing the loop.
  integer(I4P)                                 :: s               !< Counter.

  again = .false.
  s = self%index(section_name=section_name)
  if (s>0) then
    again = self%sections(s)%loop(option_pairs=option_pairs)
  endif
  endfunction loop_options_section

  function loop_options(self, option_pairs) result(again)
  !< Loop returning option name/value defined into all sections.
  !<
  !< The state of the loop is stored into the file data. A loop must be completed (until false is returned) before
  !< starting a new one.
  class(file_ini),               intent(inout) :: self            !< File data.
  character(len=:), allocatable, intent(out)   :: option_pairs(:) !< Pairs option name/value [1:2].
  logical                                      :: again           !< Flag continuing the loop.

  again = .false.
  if (allocated(self%sections)) then
    if (self%loop_s == 0) self%loop_s = 1
    do while (self%loop_s <= size(self%sections, dim=1))
      again = self%sections(self%loop_s)%loop(option_pairs=option_pairs)
      if (again) return
      self%loop_s = self%loop_s + 1 ! section completed (or without options): go to the next one
    enddo
  endif
  self%loop_s = 0
  endfunction loop_options

  subroutine parse(self, source, error)
  !< Parse file either from the self source data or from a source string.
  class(file_ini),        intent(inout)   :: self         !< File data.
  type(string),           intent(in)      :: source       !< String source.
  integer(I4P), optional, intent(out)     :: error        !< Error code.
  integer(I4P)                            :: errd         !< Error code.
  type(string), allocatable               :: tokens(:)    !< Options strings tokenized.
  type(string)                            :: token_failed !< Eventual token failed to parse.
  type(string)                            :: dummy        !< Dummy string for parsing sections.
  type(string)                            :: global       !< Options defined before the first section.
  type(string)                            :: lf_source    !< Source with LF line endings only.
  character(len=:), allocatable           :: block        !< A section header with its options.
  integer(I4P)                            :: closing      !< Position of the bracket closing a section header.
  logical                                 :: has_global   !< Flag for the presence of options before the first section.
  integer(I4P)                            :: Ns           !< Counter.
  integer(I4P)                            :: s            !< Counter.
  integer(I4P)                            :: ss           !< Counter.

  errd = err_source_missing
  ! a new source: no option of it has been read yet
  if (.not.associated(self%reads)) allocate(self%reads)
  self%reads%n = 0
  ! CR+LF (Windows) line endings: drop every CR, so that no value ends with one. Whether a formatted read keeps the CR
  ! at the end of a record is processor dependent (gfortran drops it, nvfortran keeps it), and a source string keeps it.
  lf_source = source%replace(old=achar(13), new='')
  call lf_source%split(tokens=tokens, sep=new_line('a'))

  Ns = 0
  s = 0
  global = ''
  has_global = .false.
  do while (s+1<=size(tokens, dim=1))
    s = s + 1
    if (scan(adjustl(tokens(s)), comments) == 1) cycle
    if (index(trim(adjustl(tokens(s))), "[") /= 1) then
      ! line before the first section: all the others are joined to their section in the following
      if (tokens(s)%index(self%opt_sep) > 0) has_global = .true.
      global = global//new_line('a')//trim(adjustl(tokens(s)))
      tokens(s) = comments ! forcing skip this in the following scan
    else
      Ns = Ns + 1
      dummy = trim(adjustl(tokens(s)))//new_line('a')
      ss = s
      do while (ss+1<=size(tokens, dim=1))
        ss = ss + 1
        if (index(trim(adjustl(tokens(ss))), "[") == 1) then
          ! new section... go back
          exit
        else
          ! continuation of current section
          dummy = trim(adjustl(dummy))//new_line('a')//trim(adjustl(tokens(ss)))
          tokens(ss) = comments ! forcing skip this in the following scan
        endif
      enddo
      block = dummy%chars()
      closing = index(block, ']')
      if (closing > 1 .and. len_trim(block(2:closing-1)) == 0) then
        ! section with an explicit empty header: it is the global (unnamed) section
        Ns = Ns - 1
        has_global = .true.
        global = global//new_line('a')//block(closing+1:)
        tokens(s) = comments ! forcing skip this in the following scan
      else
        tokens(s) = trim(adjustl(dummy))
      endif
    endif
  enddo

  if (has_global) Ns = Ns + 1
  if (Ns>0) then
    if (allocated(self%sections)) deallocate(self%sections) ; allocate(self%sections(1:Ns))
    s = 0
    ss = 0
    if (has_global) then
      ! options defined before the first section belong to the global (unnamed) section, that is the first one
      ss = 1
      global = '[]'//global
      call self%sections(ss)%parse(sep=self%opt_sep, source=global, error=errd, token_failed=token_failed)
      if (errd /=0 ) then
         write(stderr, '(A)')'ERROR: parse "'//token_failed//'" failed!'
      endif
    endif
    do while (s+1<=size(tokens, dim=1))
      s = s + 1
      if (scan(adjustl(tokens(s)), comments) == 1) cycle
      if (index(trim(adjustl(tokens(s))), "[") == 1) then
        ss = ss + 1
        call self%sections(ss)%parse(sep=self%opt_sep, source=tokens(s), error=errd, token_failed=token_failed)
        if (errd /=0 ) then
           write(stderr, '(A)')'ERROR: parse "'//token_failed//'" failed!'
        endif
      endif
    enddo
  elseif (allocated(self%sections)) then
    deallocate(self%sections) ! a source without sections leaves none, as a source with sections replaces them all
  endif

  if (present(error)) error = errd
  endsubroutine parse

  ! assignments
  elemental subroutine assign_file_ini(lhs, rhs)
  !< Assignment between two INI files.
  class(file_ini), intent(inout) :: lhs !< Left hand side.
  type(file_ini),  intent(in)    :: rhs !< Rigth hand side.

  call lhs%free
  if (allocated(rhs%filename)) lhs%filename = rhs%filename
  if (allocated(rhs%sections)) then
    allocate(lhs%sections(1:size(rhs%sections, dim=1)))
    lhs%sections = rhs%sections
  endif
  lhs%opt_sep = rhs%opt_sep
  if (associated(rhs%reads)) then
    allocate(lhs%reads)
    lhs%reads = rhs%reads
  endif
  endsubroutine assign_file_ini

  ! non TBP methods
  subroutine file_ini_autotest()
  !< Autotest the library functionalities.
  type(file_ini)                :: fini       !< INI File.
  character(len=:), allocatable :: source     !< Testing string.
  character(len=:), allocatable :: string     !< String option.
  real(R4P), allocatable        :: array(:)   !< Array option.
  integer(I4P)                  :: error      !< Error code.
  character(len=:), allocatable :: items(:,:) !< List of all options name/value pairs.
  character(len=:), allocatable :: item(:)    !< Option name/value couple.
  character(len=:), allocatable :: list(:)    !< Sections names list.
  integer(I4P)                  :: i          !< Counter.
  integer(I4P)                  :: s          !< Counter.

  source='[section-1]'//new_line('A')//   &
         'option-1 = one'//new_line('A')//&
         'option-2 = 2.'//new_line('A')// &
         '           3. ; this is an inline comment'//new_line('A')// &
         'option-3 = bar ; this is an inline comment'//new_line('A')//&
         '[section-2]'//new_line('A')//   &
         'option-1 = foo'
  print "(A)", ''
  print "(A)", "Testing parsing procedures"
  print "(A)", ''
  print "(A)", "Source to be parsed:"
  print "(A)", source
  call fini%load(source=source)
  print "(A)", ''
  print "(A)", "Result of parsing:"
  string = '   '
  call fini%get(section_name='section-1', option_name='option-1', val=string, error=error)
  if (error==0) print "(A,A)", '  option-1 of section-1 has values: ', string
  allocate(array(1:fini%count_values(section_name='section-1', option_name='option-2')))
  call fini%get(section_name='section-1', option_name='option-2', val=array, error=error)
  if (error==0) print "(A,3(F4.1,1X))", '  option-2 of section-1 has values: ', array
  call fini%get(section_name='section-1', option_name='option-3', val=string, error=error)
  if (error==0) print "(A,A)", '  option-3 of section-1 has values: ', string
  call fini%get(section_name='section-2',option_name='option-1', val=string, error=error)
  if (error==0) print "(A,A)", '  option-1 of section-2 has values: ', string
  print "(A)", ''

  print "(A)", "Parsed data will be saved as (having retained inline comments that are trimmed out by default):"
  call fini%print(pref='  ', unit=stdout, retain_comments=.true.)
  call fini%save(filename='foo.ini', retain_comments=.true.)
  call fini%free
  print "(A)", ''
  print "(A)", "Testing generating procedures"
  call fini%add(section_name='sec-foo')
  call fini%add(section_name='sec-foo', option_name='bar', val=-32.1_R8P)
  call fini%add(section_name='sec-foo', option_name='baz', val=' hello FiNeR! ')
  call fini%add(section_name='sec-foo', option_name='array', val=[1, 2, 3, 4])
  call fini%add(section_name='sec-bar')
  call fini%add(section_name='sec-bar', option_name='bools', val=[.true.,.false.,.false.])
  call fini%add(section_name='sec-bartolomeo')
  call fini%add(section_name='sec-bartolomeo', option_name='help', val='I am Bartolomeo')
  print "(A)", "The autogenerated INI file will be saved as:"
  call fini%print(pref='  ', unit=stdout)
  print "(A)", ''
  print "(A)", "Testing removing option baz"
  call fini%del(section_name='sec-foo', option_name='baz')
  call fini%print(pref='  ', unit=stdout)
  print "(A)", ''
  print "(A)", "Testing removing section sec-bar"
  call fini%del(section_name='sec-bar')
  call fini%print(pref='  ', unit=stdout)
  print "(A)", ''
  print "(A)", "Testing introspective methods"
  print "(A,L1)", "Is there option bar? ", fini%has_option(option_name='bar')
  print "(A,L1)", "Is there option baz? ", fini%has_option(option_name='baz')
  print "(A,L1)", "Is there section sec-bar? ", fini%has_section(section_name='sec-bar')
  print "(A,L1)", "Is there section sec-foo? ", fini%has_section(section_name='sec-foo')
  print "(A)", ''
  print "(A)", "What are all options name/values pairs? Can I have a list? Yes, you can:"
  call fini%get_items(items=items)
  do i=1, size(items, dim=1)
    print "(A)", trim(items(i, 1))//' = '//trim(items(i, 2))
  enddo
  print "(A)", ''
  print "(A)", "Testing loop method over options of a section:"
  do s=1, fini%sections_number()
    print "(A)", fini%section(s)
    do while(fini%loop(section_name=fini%section(s), option_pairs=item))
      print "(A)", '  '//trim(item(1))//' = '//trim(item(2))
    enddo
  enddo
  print "(A)", "Testing sections names list inquire:"
  call fini%get_sections_list(list)
  do s=1, fini%sections_number()
    print "(A)", 'Sec. '//trim(str(s, .true.))//': '//trim(list(s))
  enddo
  print "(A)", ''
  print "(A)", "Testing loop method over all options:"
  do while(fini%loop(option_pairs=item))
    print "(A)", '  '//trim(item(1))//' = '//trim(item(2))
  enddo
  print "(A)", ''
  print "(A)", "Testing custom separator of option name/value:, use ':' instead of '='"
  source='[section-1]'//new_line('A')//   &
         'option-1 : one'//new_line('A')//&
         'option-2 : 2.'//new_line('A')// &
         '           3.'//new_line('A')// &
         'option-3 : bar'//new_line('A')//&
         '[section-2]'//new_line('A')//   &
         'option-1 : foo'
  print "(A)", ''
  print "(A)", "Source to be parsed:"
  print "(A)", source
  call fini%free
  call fini%load(separator=':', source=source)
  print "(A)", ''
  print "(A)", "Result of parsing:"
  call fini%print(pref='  ', unit=stdout)
  ! remove "foo.ini"
  open(newunit=i, file='foo.ini') ; close(unit=i, status='DELETE')
  endsubroutine file_ini_autotest
endmodule finer_file_ini_t
