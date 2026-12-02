module conduction_routines

    use precision_parameters

    use convection_routines, only: convective_flux
    
    use cfast_types, only: room_type

    use cparams, only: u, l, q, m, w_from_wall, w_from_room, w_boundary_condition, mxrooms, nwal, mxslb, ns_mass
    use room_data, only: n_rooms, roominfo, n_cons, surface_connections, nnodes, exterior_ambient_temperature, adiabatic_walls
    use solver_data, only: nofwt, i_wallmap

    implicit none

    private

    public conduction, conductive_flux

    contains

!> \brief   interface between calculate_residuals and the conduction calculation. for each active wall surface in each routine this
!>          routine calculates the residual function
!> \brief   q'' + k dt/dx, which when zero is simply fourier's law of heat conduction.
    
!> \param   update (input): keep solution if update is 1 or 2. if update is 2 then we don't calculate delta or use fluxes_total
!> \param   dt (input): time step interval from last valid solution point
!> \param   fluxes_total (output): total flux striking walls
!> \param   delta: (output): the residual of q'' + k dt/dx
    
    subroutine conduction(update,dt,fluxes_total,delta)

    integer, intent(in) :: update
    real(eb), intent(in) :: dt, fluxes_total(mxrooms,nwal)
    real(eb), intent(out) :: delta(*)
    real(eb) :: tgrad(2), vtgrad(4*mxrooms), wtemps(nnodes), walldx(nnodes)
    real(eb) :: twint, twext, tgas, wfluxin, wfluxout
    real(eb) :: k_w(mxslb), c_w(mxslb), rho_w(mxslb)
    integer :: nslab_w, n_nodes(mxslb+1)
    integer :: ibeg, iend, iw, iroom, iwall, icond, iweq, iwb
    type(room_type), pointer :: roomptr
    integer, dimension(nwal) :: irevwc = (/2,1,3,4/)

    ! solve conduction problem for all walls

    ibeg = 1
    iend = n_cons
    wfluxin = 0.0_eb
    wfluxout = 0.0_eb

    do iw = ibeg, iend
        iroom = surface_connections(iw,w_from_room)
        iwall = surface_connections(iw,w_from_wall)
        icond = nofwt + iw

        roomptr => roominfo(iroom)
        if (adiabatic_walls.or..not.roomptr%surface_on(iwall)) then
            vtgrad(iw) = 0.0_eb
        else

            ! use exterior wall temperature from last time step to ...
            twint = roomptr%t_surfaces(1,iwall)
            twext = roomptr%t_surfaces(2,iwall)
            tgas = exterior_ambient_temperature
            iweq = i_wallmap(iroom,iwall) - nofwt
            iwb = surface_connections(iweq,w_boundary_condition)

            ! compute flux seen by exterior of wall
            if (iwb==3) then
                ! back wall is connected to the outside
                call convective_flux (irevwc(iwall),tgas,twext,wfluxout)
                wfluxout = wfluxout + sigma*(tgas**4-twext**4)
            end if
            k_w(1:mxslb) = roomptr%k_w(1:mxslb,iwall)
            c_w(1:mxslb) = roomptr%c_w(1:mxslb,iwall)
            rho_w(1:mxslb) = roomptr%rho_w(1:mxslb,iwall)
            nslab_w = roomptr%nslab_w(iwall)
            n_nodes = roomptr%nodes_w(1:mxslb+1,iwall)
            wtemps = roomptr%t_profile(1:nnodes,iwall)
            walldx = roomptr%walldx(1:nnodes,iwall)
            call conductive_flux (update,twint,twext,dt,k_w,c_w,rho_w, &
                wtemps,walldx,n_nodes,nslab_w,wfluxin,wfluxout,iwb,tgrad,1)
            roomptr%t_profile(1:nnodes,iwall) = wtemps
            ! store wall gradient
            vtgrad(iw) = tgrad(2)

            ! compute partial of wall temperature equation with respect to the wall temperature.  we assume that the
            ! partials of convective heat flux and radiative heat flux with respect to wall temperature have already
            ! been computed.  (if they were not then we wouldn't know heat flux striking the wall!
        end if
    end do

    ! dassl will try to force delta to be zero, so that fourier's law, q = -k dt/dx, is satisfied at the wall surface
    if (update/=2) then
        do iw = 1, n_cons
            icond = nofwt + iw
            iroom = surface_connections(iw,w_from_room)
            roomptr => roominfo(iroom)
            iwall = surface_connections(iw,w_from_wall)
            delta(icond) = fluxes_total(iroom,iwall) + vtgrad(iw)*roomptr%k_w(1,iwall)
        end do
    end if

    end subroutine conduction


    !> \brief   handles cfast conduction for compartment surfaces and planar targets
    !> \param   update (input): we don't keep solution unless update is 1 or 2
    !> \param   tempin (input): temperature at interior wall
    !> \param   tempout (input): temperature at exterior wall
    !> \param   dt (input):  time step interval from last valid solution point
    !> \param   wk (input): wall thermal conductivity
    !> \param   wspec (input): wall specific heat
    !> \param   wrho (input): wall density
    !> \param   wtemp (input): wall temperature profile
    !> \param   walldx (input): wall position points
    !> \param   n_nodes (input): number of nodes in each slab
    !> \param   nslab (input): number of slabs
    !> \param   wfluxin (input): flux striking interior wall
    !> \param   wfluxout (input): flux striking exterior wall
    !> \param   iwbound (input): type of boundary condition for exterior wall (1=constant temperature, 2=insulated, 3=flux based
    !>                           on ambient temperature on outside wall, 4=flux on both interior and exterior walls)
    !> \param   tgrad (output): temperature gradient
    !> \param   equation_type (input): cartesian (1) or cylindrical (2)

    subroutine conductive_flux (update,tempin,tempout,dt,wk,wspec,wrho,wtemp,walldx,n_nodes,nslab,wfluxin,wfluxout,&
                                iwbound,tgrad,equation_type)

    real(eb), intent(in) :: wk(*), wspec(*), wrho(*), walldx(*), tempin, tempout, dt, wfluxin, wfluxout
    integer, intent(in) :: update, nslab, iwbound, n_nodes(*),equation_type
    real(eb), intent(inout) :: wtemp(*), tgrad(2)
    integer :: nx, i, ibeg, iend, islab, nintx, ibreak
    real(eb) :: a(n_nodes(1)), b(n_nodes(1)), c(n_nodes(1)), r(n_nodes(1)), tnew(n_nodes(1)), tderiv(n_nodes(1)), ddif(3),&
                rdx(n_nodes(1)), rdxn(n_nodes(1))
    real(eb) :: alpha, rho_c, total_thickness

    nx = n_nodes(1)

    ! construct right hand side (rhs) of tri-diagonal system for interior nodes.  rhs at boundary and slab break
    ! points are defined farther down.

    tnew(2:nx-1) = wtemp(2:nx-1)

    ! construct radial points

    if (equation_type==1) then
        do i = 1, nx-1
            if (i>1) rdx(i)  = 2._eb/(walldx(i)+walldx(i-1))
            rdxn(i) = 1._eb/walldx(i)
        enddo
    else
        total_thickness = sum(walldx(1:nx-1))
        r(1) = total_thickness
        do i = 2, nx
            r(i) = r(i-1) - walldx(i-1)
        enddo
        do i = 1, nx-1
            if (i>1) rdx(i) = 2._eb/(r(i)*(walldx(i)+walldx(i-1)))
            rdxn(i) = 0.5_eb*(r(i)**2-r(i+1)**2)/walldx(i)**2
        enddo
    endif

    ! set up tri-diagonal coefficient matrix

    ! setup first row
!   if (iwbound/=4) then
!       a(1) = 1.0_eb
!       b(1) = 0.0_eb
!       c(1) = 0.0_eb
!       tnew(1) = tempin
!   else
        a(1) = 1.0_eb
        b(1) = 0.0_eb
        c(1) = -1.0_eb
        tnew(1) = walldx(1)*wfluxin/wk(1)
!   end if

    ! do interior points for each slab

    iend = 0
    do islab = 1, nslab
        nintx = n_nodes(1+islab)
        alpha = wk(islab)/(wspec(islab)*wrho(islab))
        ibeg = iend + 2
        iend = ibeg + nintx - 1
        do i = ibeg, iend
            b(i) = -dt*alpha*rdxn(i-1)*rdx(i)
            c(i) = -dt*alpha*rdxn(i)  *rdx(i)
            a(i) = 1.0_eb - b(i) - c(i)
        end do
    end do

    ! do break points between each slab

    ibreak = 1
    do islab = 2, nslab
        nintx = n_nodes(islab)
        ibreak = ibreak + nintx + 1
        rho_c = 0.5_eb*(wrho(islab)*wspec(islab)+wrho(islab-1)*wspec(islab-1))
        b(ibreak) = -dt*wk(islab-1)*rdxn(ibreak-1)*rdx(ibreak)/rho_c
        c(ibreak) = -dt*wk(islab)  *rdxn(ibreak)  *rdx(ibreak)/rho_c
        a(ibreak) = 1._eb - b(ibreak) - c(ibreak)
    end do

    ! setup last row, note: last row depends on form of boundary condition

    if (iwbound==1) then

        ! constant temperature boundary condition (if we ever solve for both interior and exterior wall temperatures
        ! then use change tnew(nx) = tamb to tnew(nx) = tempout)
        a(nx) = 1.0_eb
        b(nx) = 0.0_eb
        c(nx) = 0.0_eb
        tnew(nx) = tempout
    else if (iwbound==2) then

        ! insulated boundary condition
        a(nx) = 1.0_eb
        b(nx) = -1.0_eb
        c(nx) = 0.0_eb
        tnew(nx) = 0.0_eb
    else if (iwbound==3.or.iwbound==4) then

        ! flux boundary condition (using lagged temperatures
        a(nx) = 1.0_eb
        b(nx) = -1.0_eb
        c(nx) = 0.0_eb
        tnew(nx) = walldx(nx-1)*wfluxout/wk(nslab)
    end if

    ! now perform an l-u factorization of this matrix (see atkinson p.455) note: matrix is
    ! diagonally dominant so we don't have to pivot

    ! note we do the following in case a(1) is not 1
    c(1) = c(1)/a(1)
    do i = 2, nx - 1
        a(i) = a(i) - b(i)*c(i-1)
        c(i) = c(i)/a(i)
    end do
    a(nx) = a(nx) - b(nx)*c(nx-1)
    tderiv(1:nx) = 0.0_eb
    tderiv(1) = 1.0_eb

    ! now construct guess at new temperature profile

    ! forward substition
    tnew(1) = tnew(1)/a(1)
    tderiv(1) = tderiv(1)/a(1)
    do i = 2, nx
        tnew(i) = (tnew(i)-b(i)*tnew(i-1))/a(i)
        tderiv(i) = (tderiv(i)-b(i)*tderiv(i-1))/a(i)
    end do

    ! backward substition
    do i = nx - 1, 1, -1
        tnew(i) = tnew(i) - c(i)*tnew(i+1)
        tderiv(i) = tderiv(i) - c(i)*tderiv(i+1)
    end do

    ! we don't keep solution unless update is 1 or 2
    if (update/=0) then
        wtemp(1:nx) = tnew(1:nx)
    end if

    ! estimate temperature gradient at wall surface by constructing a quadratic polynomial that
    ! interpolates first three data points in the temperature profile.  we will use divided differences.

    ! first divided difference
    ddif(1) = (tnew(2)-tnew(1))/walldx(1)
    ddif(2) = (tnew(3)-tnew(2))/walldx(2)

    ! second divided difference
    ddif(2) = (ddif(2)-ddif(1))/(walldx(1)+walldx(2))

    tgrad(1) = (ddif(1)-ddif(2)*walldx(1))
    tgrad(2) = (tnew(2)-tnew(1))/walldx(1)

    end subroutine conductive_flux

end module conduction_routines
