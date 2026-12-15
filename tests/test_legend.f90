! A legend's text over its frame.
!
! The frame of a legend is filled with the legend's face, which hides
! whatever was drawn under it. Every piece of text that lies in the frame,
! its title as much as its labels, must therefore be drawn after it. A
! renderer that records the order in which it is called checks that, for
! a legend with a title, in one column and in two, in each corner.
module test_legend
    use fplotlib
    use fplotlib_render
    use fplotlib_draw, only: render_figure
    implicit none
    private

    public :: legend_check

    ! The legend frame (the only rectangle drawn with rounded corners)
    ! and the text in it, each with when it was drawn.
    type, extends(renderer_t) :: order_renderer_t
        integer :: n_call = 0
        integer :: frame_at = 0
        real(dp) :: box(4) = 0.0_dp   ! x, y, w, h of the frame
        integer :: n_text = 0
        real(dp) :: text_xy(2, 64) = 0.0_dp
        integer :: text_at(64) = 0
    contains
        procedure :: open_canvas_impl => ord_open
        procedure :: close_canvas_impl => ord_close
        procedure :: draw_path_impl => ord_path
        procedure :: draw_rect_impl => ord_rect
        procedure :: draw_circle_impl => ord_circle
        procedure :: draw_markers_impl => ord_markers
        procedure :: draw_glyphs_impl => ord_glyphs
        procedure :: draw_image_impl => ord_image
    end type order_renderer_t

contains

    subroutine legend_check(nfail)
        integer, intent(out) :: nfail
        character(len=*), parameter :: locs(4) = [character(len=12) :: &
                                                  "upper right", "upper left", "lower left", "lower right"]
        integer :: i, ncol

        nfail = 0
        do i = 1, size(locs)
            do ncol = 1, 2
                call check_case(trim(locs(i)), ncol, nfail)
            end do
        end do
        print "(a, i0)", "legend: text over the frame, failures = ", nfail
    end subroutine legend_check

    subroutine check_case(loc, ncol, nfail)
        character(len=*), intent(in) :: loc
        integer, intent(in) :: ncol
        integer, intent(inout) :: nfail
        type(order_renderer_t) :: r
        real(dp) :: x(20)
        integer :: i, n_in
        character(len=64) :: what

        x = [(real(i, dp), i = 1, 20)]
        call figure()
        call plot(x, x, label="alpha")
        call plot(x, 0.5_dp*x, label="beta")
        call plot(x, 0.25_dp*x, label="gamma")
        call legend(loc=loc, ncol=ncol, title="series")
        call render_figure(r)
        call close()

        write (what, "(a, ', ncol=', i0)") loc, ncol
        if (r%frame_at == 0) then
            print "(a)", "legend ("//trim(what)//"): no frame drawn"
            nfail = nfail + 1
            return
        end if
        n_in = 0
        do i = 1, r%n_text
            if (.not. inside(r%box, r%text_xy(:, i))) cycle
            n_in = n_in + 1
            if (r%text_at(i) < r%frame_at) then
                print "(a, 2f8.2)", "legend ("//trim(what)//"): text drawn under the frame at", &
                    r%text_xy(:, i)
                nfail = nfail + 1
            end if
        end do
        ! The title and the three labels.
        if (n_in < 4) then
            print "(a, i0, a)", "legend ("//trim(what)//"): ", n_in, " pieces of text in the frame"
            nfail = nfail + 1
        end if
    end subroutine check_case

    pure logical function inside(box, p)
        real(dp), intent(in) :: box(4), p(2)
        inside = p(1) >= box(1) .and. p(1) <= box(1) + box(3) .and. &
                 p(2) >= box(2) .and. p(2) <= box(2) + box(4)
    end function inside

    subroutine ord_open(self, width, height, bg_rgb, bg_alpha, x0, y0)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: width, height
        integer, intent(in), optional :: bg_rgb(3)
        real(dp), intent(in), optional :: bg_alpha, x0, y0
        self%n_call = 0
        self%frame_at = 0
        self%n_text = 0
    end subroutine ord_open

    subroutine ord_close(self)
        class(order_renderer_t), intent(inout) :: self
    end subroutine ord_close

    subroutine ord_path(self, x, y, verbs, n_verb, paint)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: x(:), y(:)
        integer, intent(in) :: verbs(:), n_verb
        type(paint_t), intent(in) :: paint
        self%n_call = self%n_call + 1
    end subroutine ord_path

    subroutine ord_rect(self, x, y, w, h, paint, radius)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: x, y, w, h
        type(paint_t), intent(in) :: paint
        real(dp), intent(in), optional :: radius
        self%n_call = self%n_call + 1
        if (present(radius)) then
            if (radius > 0.0_dp) then
                self%frame_at = self%n_call
                self%box = [x, y, w, h]
            end if
        end if
    end subroutine ord_rect

    subroutine ord_circle(self, cx, cy, r, paint)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: cx, cy, r
        type(paint_t), intent(in) :: paint
        self%n_call = self%n_call + 1
    end subroutine ord_circle

    subroutine ord_markers(self, x, y, mx, my, mverbs, n_mverb, paint)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: x(:), y(:), mx(:), my(:)
        integer, intent(in) :: mverbs(:), n_mverb
        type(paint_t), intent(in) :: paint
        self%n_call = self%n_call + 1
    end subroutine ord_markers

    subroutine ord_glyphs(self, x, y, run, paint, angle)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: x, y
        type(glyphrun_t), intent(in) :: run
        type(paint_t), intent(in) :: paint
        real(dp), intent(in) :: angle
        self%n_call = self%n_call + 1
        if (self%n_text >= size(self%text_at)) return
        self%n_text = self%n_text + 1
        self%text_xy(:, self%n_text) = [x, y]
        self%text_at(self%n_text) = self%n_call
    end subroutine ord_glyphs

    subroutine ord_image(self, x, y, w, h, rgba, nx, ny, paint)
        class(order_renderer_t), intent(inout) :: self
        real(dp), intent(in) :: x, y, w, h
        integer, intent(in) :: nx, ny
        integer, intent(in) :: rgba(:, :, :)
        type(paint_t), intent(in) :: paint
        self%n_call = self%n_call + 1
    end subroutine ord_image

end module test_legend
