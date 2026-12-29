module TensorHypercontraction
      use arithmetic
      use BeckeGrid
      use grid_definitions
      use GridFunctions
      use real_linalg
      use basis_sets
      use TwoStepCholesky
      use sys_definitions
      use thc_definitions
      use TwoStepCholesky_definitions
      use periodic
      use LebedevGrid

      implicit none

      type TCompressedVecs
            real(F64), dimension(:, :), allocatable :: L
      end type TCompressedVecs

contains

      subroutine thc_Test(Zgk, Xgp, AOBasis)            
            real(F64), dimension(:, :), intent(in) :: Zgk
            real(F64), dimension(:, :), intent(in) :: Xgp
            type(TAOBasis), intent(in)             :: AOBasis

            real(F64), parameter :: Kappa = ZERO
            integer :: PtrOffset, MaxNAngFunc
            real(F64), dimension(:, :), allocatable :: Zgh
            integer :: NGrid

            NGrid = size(Zgk, dim=1)
            allocate(Zgh(NGrid, NGrid))
            call real_abT(Zgh, Zgk, Zgk)
            !
            ! Select the set of two-electron integral subroutines:
            ! Cartesian or spherical AOs
            !
            if (AOBasis%SpherAO) then
                  PtrOffset = AUTO2E_SPHER_OFFSET
                  MaxNAngFunc = 2 * AOBasis%LmaxGTO + 1
            else
                  PtrOffset = 0
                  MaxNAngFunc = ((AOBasis%LmaxGTO + 1) * (AOBasis%LmaxGTO + 2)) / 2
            end if
            if (AOBasis%SpherAO) then
                  associate ( &
                        NAngFunc => AOBasis%NAngFuncSpher, &
                        NormFactors => AOBasis%NormFactorsSpher, &
                        ShellLoc => AOBasis%ShellLocSpher &
                        )                        
                        call thc_Test_pqpq(Zgh, Xgp, &
                              AOBasis%ShellCenters, &
                              AOBasis%AtomCoords, &
                              AOBasis%ShellParamsIdx, &
                              AOBasis%ShellMomentum, &
                              NAngFunc, &
                              AOBasis%NPrimitives, &
                              AOBasis%CntrCoeffs, &
                              AOBasis%Exponents, &
                              NormFactors, Kappa, &
                              MaxNAngFunc, &
                              AOBasis%NShells, &
                              ShellLoc, &
                              PtrOffset)
                  end associate
            else
                  associate ( &
                        NAngFunc => AOBasis%NAngFuncCart, &
                        NormFactors => AOBasis%NormFactorsCart, &
                        ShellLoc => AOBasis%ShellLocCart &
                        )
                        call thc_Test_pqpq(Zgh, Xgp, &
                              AOBasis%ShellCenters, &
                              AOBasis%AtomCoords, &
                              AOBasis%ShellParamsIdx, &
                              AOBasis%ShellMomentum, &
                              NAngFunc, &
                              AOBasis%NPrimitives, &
                              AOBasis%CntrCoeffs, &
                              AOBasis%Exponents, &
                              NormFactors, Kappa, &
                              MaxNAngFunc, &
                              AOBasis%NShells, &
                              ShellLoc, &
                              PtrOffset)
                  end associate
            end if
      end subroutine thc_Test


      subroutine thc_Test_pqpq(Zgh, Xgp, ShellCenters, AtomCoords, ShellParamsIdx, &
            ShellMomentum, NAngFunc, NPrimitives, CntrCoeffs, Exponents, NormFactors, Kappa, &
            MaxNAngFunc, NShells, ShellLoc, PtrOffset)
            
            real(F64), dimension(:, :), intent(in)             :: Zgh
            real(F64), dimension(:, :), intent(in)             :: Xgp
            integer, dimension(NShells), intent(in)            :: ShellCenters
            real(F64), dimension(:, :), intent(in)             :: AtomCoords
            integer, dimension(:), intent(in)                  :: ShellParamsIdx
            integer, dimension(:), intent(in)                  :: ShellMomentum
            integer, dimension(:), intent(in)                  :: NAngFunc
            integer, dimension(:), intent(in)                  :: NPrimitives
            real(F64), dimension(:, :), intent(in)             :: CntrCoeffs
            real(F64), dimension(:, :), intent(in)             :: Exponents
            real(F64), dimension(:, :), intent(in)             :: NormFactors
            real(F64), intent(in)                              :: Kappa
            integer, intent(in)                                :: MaxNAngFunc
            integer, intent(in)                                :: NShells
            integer, dimension(:), intent(in)                  :: ShellLoc
            integer, intent(in)                                :: PtrOffset

            integer :: n
            integer :: AtomA, AtomB, ShA, ShB, Lb, Nb, La, Na
            real(F64) :: Diff, RelDiff
            integer :: p0, p1, q0, q1
            integer :: ShellParamsA, ShellParamsB
            real(F64), dimension(MaxNAngFunc**4) :: Vexact
            real(F64), dimension(MaxNAngFUnc**4) :: Vapprox
            real(F64), dimension(3) :: MaxAbsError, MaxRelError

            MaxAbsError = ZERO
            MaxRelError = ZERO
            ShellB: do ShB = 1, NShells
                  AtomB = ShellCenters(ShB)
                  ShellParamsB = ShellParamsIdx(ShB)
                  Lb = ShellMomentum(ShellParamsB)
                  Nb = NAngFunc(ShellParamsB)
                  ShellA: do ShA = ShB, NShells
                        AtomA = ShellCenters(ShA)
                        ShellParamsA = ShellParamsIdx(ShA)
                        La = ShellMomentum(ShellParamsA)
                        Na = NAngFunc(ShellParamsA)
                        
                        call Auto2eERI(PtrOffset+auto2e_idx(Lb, La, Lb, La))%ptr( &
                              Vexact, &
                              !
                              ! ShellB
                              !
                              AtomCoords(:, AtomB), CntrCoeffs(:, ShellParamsB), &
                              NormFactors(:, ShellParamsB), Exponents(:, ShellParamsB), &
                              NPrimitives(ShellParamsB), &
                              !
                              ! ShellA
                              !
                              AtomCoords(:, AtomA), CntrCoeffs(:, ShellParamsA), &
                              NormFactors(:, ShellParamsA), Exponents(:, ShellParamsA), &
                              NPrimitives(ShellParamsA), &
                              !
                              ! ShellB
                              !
                              AtomCoords(:, AtomB), CntrCoeffs(:, ShellParamsB), &
                              NormFactors(:, ShellParamsB), Exponents(:, ShellParamsB), &
                              NPrimitives(ShellParamsB), &
                              !
                              ! ShellA
                              !
                              AtomCoords(:, AtomA), CntrCoeffs(:, ShellParamsA), &
                              NormFactors(:, ShellParamsA), Exponents(:, ShellParamsA), &
                              NPrimitives(ShellParamsA), &
                              Kappa)

                        p0 = ShellLoc(ShA)
                        p1 = ShellLoc(ShA) + Na - 1
                        q0 = ShellLoc(ShB)
                        q1 = ShellLoc(ShB) + Nb - 1
                        call thc_Test_Vapprox(Vapprox, Zgh, &
                              Xgp(:, p0:p1), Xgp(:, q0:q1), Xgp(:, p0:p1), Xgp(:, q0:q1), &
                              Na, Nb, Na, Nb)

                        do n = 1, Na*Nb*Na*Nb
                              Diff = abs(Vapprox(n)-Vexact(n))
                              if (Diff > MaxAbsError(1)) then
                                    MaxAbsError(1) = Diff
                                    MaxAbsError(2) = Vapprox(n)
                                    MaxAbsError(3) = Vexact(n)
                              end if
                              if (abs(Vexact(n)) > 1.0E-6_F64) then
                                    RelDiff = abs(Vapprox(n)-Vexact(n))/abs(Vexact(n))
                                    if (RelDiff > MaxRelError(1)) then
                                          MaxRelError(1) = RelDiff
                                          MaxRelError(2) = Vapprox(n)
                                          MaxRelError(3) = Vexact(n)
                                    end if
                              end if
                        end do
                        
                  end do ShellA
            end do ShellB

            call msg("Performed tests of diagonal Coulomb integrals (pq|pq)")
            call msg("Largest absolute error |Vexact-Vapprox|           " // str(MaxAbsError(1),d=1))
            call msg("Vapprox                                           " // str(MaxAbsError(2),d=8))
            call msg("Vexact                                            " // str(MaxAbsError(3),d=8))
            call msg("Largest relative error |Vexact-Vapprox|/|Vexact|  " // str(MaxRelError(1),d=1))
            call msg("Vapprox                                           " // str(MaxRelError(2),d=8))
            call msg("Vexact                                            " // str(MaxRelError(3),d=8))
      end subroutine thc_Test_pqpq


      subroutine thc_Test_Vapprox(V, Zgh, Xgp, Xgq, Xhr, Xhs, Na, Nb, Nc, Nd)
            real(F64), dimension(Na, Nb, Nc, Nd), intent(out) :: V
            real(F64), dimension(:, :), intent(in)            :: Zgh
            real(F64), dimension(:, :), intent(in)            :: Xgp
            real(F64), dimension(:, :), intent(in)            :: Xgq
            real(F64), dimension(:, :), intent(in)            :: Xhr
            real(F64), dimension(:, :), intent(in)            :: Xhs
            integer, intent(in)                               :: Na, Nb
            integer, intent(in)                               :: Nc, Nd

            integer :: p, q, r, s, g, h
            integer :: NGrid

            NGrid = size(Zgh, dim=1)
            V = ZERO
            do s = 1, Nd
                  do r = 1, Nc
                        do q = 1, Nb
                              do p = 1, Na
                                    do h = 1, NGrid
                                          do g = 1, NGrid
                                                V(p, q, r, s) = V(p, q, r, s) + Xgp(g, p) * Xgq(g, q) * &
                                                      Xhr(h, r) * Xhs(h, s) * Zgh(g, h)
                                          end do
                                    end do
                              end do
                        end do
                  end do
            end do
      end subroutine thc_Test_Vapprox


      subroutine thc_CoulombMatrix_QuadraticMemory(THCGrid, Chol2Vecs, AOBasis, System, THCParams, Chol2Params)
            type(TCoulTHCGrid), intent(out) :: THCGrid
            type(TChol2Vecs), intent(out)   :: Chol2Vecs
            type(TAOBasis), intent(in)      :: AOBasis
            type(TSystem), intent(in)       :: System
            type(TTHCParams), intent(in)    :: THCParams
            type(TChol2Params), intent(in)  :: Chol2Params

            real(F64), dimension(1, 1, 1) :: Rkpq

            if (.not. THCParams%QuadraticMemory) then
                  call msg("Invalid value of QuadraticMemory", MSG_ERROR)
                  error stop
            end if
            !
            ! Locate pivots of the Coulomb matrix. This step is required before
            ! generating the Z matrix.
            !
            call chol2_Algo_Koch_JCP2019(Chol2Vecs, AOBasis, Chol2Params)            
            call thc_Grid( &
                  THCGrid%Xgp, &
                  THCGrid%NGrid, &
                  THCGrid%NGridReduced, &
                  AOBasis, System, THCParams)
            call thc_Z( &
                  THCGrid%Zgk, &
                  THCGrid%ZgkReduced, &
                  THCGrid%NGrid, &
                  THCGrid%NGridReduced, &
                  THCGrid%Xgp, &
                  Rkpq, Chol2Vecs, Chol2Params, AOBasis, THCParams)
      end subroutine thc_CoulombMatrix_QuadraticMemory


      subroutine thc_ReduceGrid(THCGrid)
            type(TCoulTHCGrid), intent(inout) :: THCGrid
            
            real(F64), dimension(:, :), allocatable :: XgpFull
            integer :: NCholesky, NAO
            integer :: NGridReduced

            if (THCGrid%NGridReduced < THCGrid%NGrid) then
                  NGridReduced = THCGrid%NGridReduced
                  NCholesky = size(THCGrid%Zgk, dim=2)
                  NAO = size(THCGrid%Xgp, dim=2)
                  THCGrid%NGrid = NGridReduced
                  !
                  ! Remove the points outside of the reduced-size grid
                  !
                  call move_alloc(From=THCGrid%ZgkReduced, to=THCGrid%Zgk)
                  call move_alloc(From=THCGrid%Xgp, to=XgpFull)
                  allocate(THCGrid%Xgp(NGridReduced, NAO))
                  THCGrid%Xgp(:, :) = XgpFull(1:NGridReduced, :)
                  deallocate(XgpFull)
            end if
      end subroutine thc_ReduceGrid
      

      subroutine thc_Grid(Xgp, NGrid, NGridReduced, AOBasis, System, THCParams)
            !
            ! Construct a Cholesky-pruned molecular grid for the THC decomposition
            !
            ! (1) Generate initial Becke grid with atomic block bounds
            ! (2) Pre-prune each atomic grid block independently via pivoted Cholesky
            ! (3) Reduce the molecular candidate set by computing the pivots of
            !
            !     S(g,h) = Sum(pq) X(g,pq)X(h,pq)
            !
            ! The pivots of S correspond to the linearly independent columns
            ! of X(g,pq) in rank-revealing QR decomposition of X (Ref. 1).
            ! The matrix S for the molecular grid is too big to be kept in memory
            ! so it's recomputed on the fly (M. Lesiuk, private communication).
            ! The Cholesky decomposition of S is equivalent to the pivot-only
            ! first step of the algorithm of Koch et al. (Ref. 3). The grid
            ! points below the pivot threshold are removed by dynamic
            ! reallocation of arrays between macro iterations of Cholesky.
            !
            ! This algorithm only generates pivots and full Cholesky vectors
            ! are never computed.
            !
            !
            ! 1. Robert M. Parrish, Edward G. Hohenstein, Todd J. Martinez,
            !    and C. David Sherrill, Tensor hypercontraction. II. Least-squares
            !    renormalization, J. Chem. Phys. 137, 224106 (2012);
            !    doi: 10.1063/1.4768233
            !
            ! 2. Devin A. Matthews, Improved Grid Optimization and
            !    Fitting in Least Squares Tensor Hypercontraction,
            !    J. Chem. Theory Comput. 16, 1382 (2020);
            !    doi: 10.1021/acs.jctc.9b01205
            !
            ! 3. S.D. Folkestad, E.F. Kjonstad, and H. Koch,
            !    An efficient algorithm for Cholesky decomposition of electron
            !    repulsion integrals, J. Chem. Phys. 150, 194112 (2019);
            !    doi: 10.1063/1.5083802
            !
            ! 4. Ruiyan Wang, Andreas Erbs Hillers-Bendtsen, and Todd J. Martinez,
            !    Two-Stage Local/Global Cholesky Grid Pruning for Tensor
            !    Hypercontraction, arXiv:2612.32333 (2026)
            !
            real(F64), dimension(:, :), allocatable, intent(out) :: Xgp
            integer, intent(out)                                 :: NGrid
            integer, intent(out)                                 :: NGridReduced
            type(TAOBasis), intent(in)                           :: AOBasis
            type(TSystem), intent(in)                            :: System
            type(TTHCParams), intent(in)                         :: THCParams

            real(F64), dimension(:), allocatable :: X, Y, Z, W
            integer, dimension(:, :), allocatable :: AtomGridLoc
            integer, dimension(KNOWN_ELEMENTS) :: LebedevLmin_
            integer :: NAO
            real(F64) :: t_Grid
            type(TClock) :: timer_Grid

            call clock_start(timer_Grid)
            call blankline()
            call toprule()
            call msg("Tensor hypercontraction")
            call midrule()
            !
            ! Atomic orbital values at the nodes of the base grid. The orbitals are transformed
            ! to the spherical basis if AOBasis%SpherAO==.true.
            !
            if (AOBasis%SpherAO) then
                  NAO = AOBasis%NAOSpher
            else
                  NAO = AOBasis%NAOCart
            end if
            LebedevLmin_ = THCParams%LebedevLmin
            call thc_CoreLebedevLmin(LebedevLmin_, AOBasis, System)
            call becke_MolecularGrid_x(X, Y, Z, W, AtomGridLoc, NGrid, &
                  THCParams%BeckeGridKind, System, AOBasis, &
                  THCParams%PhiSquaredThresh, LebedevLmin_, THCParams%NRadial)
            deallocate(W)
            if (THCParams%LocalPruning) then
                  call thc_LocalChol_Pivots(X, Y, Z, NGrid, AtomGridLoc, &
                        AOBasis, THCParams%QRThreshLocal, &
                        THCParams%PhiSquaredThresh)
            end if
            deallocate(AtomGridLoc)
            !
            ! Molecular grid pruning by rank-revealing Cholesky decomposition.
            !
            ! The Cholesky decomposition is used here instead of QR becuase
            ! it produces the same permuation matrix P but does not require
            ! the construction of full matrix X(pq,g). Instead of X, this
            ! variant employs the Cholesky decomposition of a smaller oveverlap
            ! matrix S(g,h)=Sum(pq)X(pq,g)*X(pq,h). S(g,h) is built on the fly,
            ! in blocks, without the need for memory storage.
            !
            call thc_Chol_Pivots(X, Y, Z, NGrid, NGridReduced, AOBasis, &
                  THCParams%QRThresh, THCParams%QRThreshReduced, &
                  THCParams%BlockDim, THCParams%MaxNTentative)
            allocate(Xgp(NGrid, NAO))
            call gridfunc_Orbitals(Xgp, X, Y, Z, NGrid, NAO, AOBasis)
            call thc_normalize_Xgp(Xgp)
            t_Grid = clock_readwall(timer_Grid)
            call msg("THC grid completed in " // str(t_Grid,d=1) // " seconds")
      end subroutine thc_Grid


      pure function thc_CoreL(Z)
            !
            ! Highest angular momentum of the shells below the valence
            ! shell of element Z. These compact shells, multiplied by
            ! basis functions of high angular momentum, set the Lebedev
            ! order the THC parent grid needs around the nucleus.
            !
            integer :: thc_CoreL
            integer, intent(in) :: Z

            select case (Z)
            case (1:2)
                  thc_CoreL = 0   ! no core
            case (3:10)
                  thc_CoreL = 0   ! 1s
            case (11:20)
                  thc_CoreL = 1   ! 2p, 3p
            case (21:57)
                  thc_CoreL = 2   ! 3d, 4d
            case default
                  thc_CoreL = 3   ! 4f
            end select
      end function thc_CoreL


      subroutine thc_CoreLebedevLmin(LebedevLmin, AOBasis, System)
            !
            ! Raise the minimum Lebedev order of each element from sodium on
            ! to 2*(Lcore + Lmax + Lextra) + 1. Lmax is the highest angular
            ! momentum over all atoms of the element, ghosts included. Lextra
            ! covers the products of the core shells with diffuse functions
            ! of other centres.
            !
            integer, dimension(:), intent(inout) :: LebedevLmin
            type(TAOBasis), intent(in)           :: AOBasis
            type(TSystem), intent(in)            :: System

            integer, dimension(:), allocatable :: ZList, ZCount, AtomElementMap, LmaxElements
            integer :: a, k, L, NElements, Z
            integer, parameter :: Lextra = 2

            allocate(AtomElementMap(System%NAtoms))
            call sys_ElementsList(ZList, ZCount, AtomElementMap, NElements, System, SYS_ALL_ATOMS)
            allocate(LmaxElements(NElements))
            LmaxElements = 0
            do a = 1, System%NAtoms
                  k = AtomElementMap(a)
                  LmaxElements(k) = max(LmaxElements(k), AOBasis%MaxAtomL(a))
            end do
            do k = 1, NElements
                  Z = ZList(k)
                  if (Z >= THC_CORE_FLOOR_ZMIN) then
                        L = 2 * (thc_CoreL(Z) + LmaxElements(k) + Lextra) + 1
                        L = max(L, LebedevLmin(Z))
                        LebedevLmin(Z) = min(L, LEBEDEV_LMAX)
                  end if
            end do
      end subroutine thc_CoreLebedevLmin


      subroutine thc_Z(Zgk, ZgkReduced, NGrid, NGridReduced, Xgp, Rkpq, Chol2Vecs, &
            Chol2Params, AOBasis, THCParams)
            !
            ! Compute the Z factor of the THC decomposition
            ! of Cholesky-decomposed Coulomb integrals (Eq. 13 in Ref. 1)
            !
            ! (pq|rs) = Sum(k) R(k,pq)*R(k,rs)
            ! = Sum(gh) X(g,p)*X(g,q)*Z(g,h)*X(h,r)*X(h,s)
            ! = Sum(gh)Sum(k) X(g,p)*X(g,q)*Z'(g,k)*Z'(h,k)*X(h,r)*X(h,s)
            !
            ! where X is the vector of weighted orbital values on the molecular grid, also
            ! referred to as the collocation vector. The matrix Z'(g,k) is smaller
            ! than Z(g,h)
            !
            ! Z(g,h) = Sum(k=1...NCholesky) Z'(g,k)*Z'(h,k)
            ! g,h = 1...NGrid,  k = 1...NCholesky,
            ! in numerical tests NCholesky < NGrid
            !
            ! Z'(g,k) is obtained using the LDL**T decomposition.
            !
            ! 1. Robert M. Parrish, Edward G. Hohenstein, Todd J. Martinez,
            !    and C. David Sherrill, Tensor hypercontraction. II. Least-squares
            !    renormalization, J. Chem. Phys. 137, 224106 (2012);
            !    doi: 10.1063/1.4768233
            !
            ! 2. Devin A. Matthews, Improved Grid Optimization and
            !    Fitting in Least Squares Tensor Hypercontraction
            !    J. Chem. Theory Comput. 16, 1382 (2020);
            !    doi: 10.1021/acs.jctc.9b01205
            !
            real(F64), dimension(:, :), allocatable, intent(out) :: Zgk
            real(F64), dimension(:, :), allocatable, intent(out) :: ZgkReduced
            integer, intent(in)                                  :: NGrid
            integer, intent(in)                                  :: NGridReduced
            real(F64), dimension(:, :), intent(in)               :: Xgp
            real(F64), dimension(:, :, :), intent(in)            :: Rkpq
            type(TChol2Vecs), intent(in)                         :: Chol2Vecs
            type(TChol2Params), intent(in)                       :: Chol2Params
            type(TAOBasis), intent(in)                           :: AOBasis
            type(TTHCParams), intent(in)                         :: THCParams
            
            real(F64), dimension(:, :), allocatable :: Sgh
            integer :: ThisImage
            integer :: NAO, NCholesky
            real(F64) :: t_Z
            type(TClock) :: timer_Z

            ThisImage = this_image()
            call msg("Least squares fitting of Z: LDL**T linear system solver")
            if (THCParams%QuadraticMemory) then
                  call msg("thc_Z will generate full-dimension Cholesky vecs on the fly")
            else
                  call msg("thc_Z will use precomputed full set of Cholesky vectors")
            end if
            call clock_start(timer_Z)
            NAO = size(Xgp, dim=2)
            NCholesky = Chol2Vecs%NVecs
            allocate(Zgk(NGrid, NCholesky))
            call thc_XR(Zgk, Rkpq, Xgp, NGrid, AOBasis, THCParams%QuadraticMemory, &
                  Chol2Vecs, Chol2Params)
            if (NGridReduced < NGrid) then
                  allocate(ZgkReduced(NGridReduced, NCholesky))
                  ZgkReduced(:, :) = Zgk(1:NGridReduced, :)
            end if
            if (ThisImage == 1) then
                  allocate(Sgh(NGrid, NGrid))
                  call thc_S(Sgh, Xgp, NGrid)
                  call real_Axb_symmetric_sysv(Zgk, Sgh)
                  if (NGridReduced < NGrid) then
                        deallocate(Sgh)
                        allocate(Sgh(NGridReduced, NGridReduced))
                        call thc_S(Sgh, Xgp, NGridReduced)
                        call real_Axb_symmetric_sysv(ZgkReduced, Sgh)
                  end if
            end if
            call co_broadcast(Zgk, source_image=1)
            if (NGridReduced < NGrid) then
                  call co_broadcast(ZgkReduced, source_image=1)
            end if
            t_Z = clock_readwall(timer_Z)
            call msg("THC least squares completed in " // str(t_Z,d=1) // " seconds")
            call blankline()
            sync all
      end subroutine thc_Z


      subroutine thc_XR(XRgk, Rkpq, Xgp, NGrid, AOBasis, QuadraticMemory, Chol2Vecs, Chol2Params)
            !
            ! Compute metric matrix E(1:NGrid, 1:NGrid) = XR(1:NGrid,1:NCholesky)*XR(1:NGrid,1:NCholesky)
            ! (Eq. 35 in Ref. 1).
            !
            ! 1. Robert M. Parrish, Edward G. Hohenstein, Todd J. Martinez,
            !    and C. David Sherrill, Tensor hypercontraction. II. Least-squares
            !    renormalization, J. Chem. Phys. 137, 224106 (2012); doi: 10.1063/1.4768233
            !
            real(F64), dimension(:, :), intent(out)              :: XRgk
            real(F64), dimension(:, :, :), intent(in)            :: Rkpq
            real(F64), dimension(:, :), intent(in)               :: Xgp
            integer, intent(in)                                  :: NGrid
            type(TAOBasis), intent(in)                           :: AOBasis
            logical, intent(in)                                  :: QuadraticMemory
            type(TChol2Vecs), intent(in)                         :: Chol2Vecs
            type(TChol2Params), intent(in)                       :: Chol2Params

            integer :: X, Y, L
            integer :: Npq
            integer :: MaxSubsetDim, ldR
            integer :: ThisImage
            real(F64), dimension(:, :), allocatable :: Xgpq
            real(F64), dimension(:, :), allocatable :: Wabrs
            real(F64), dimension(:, :), allocatable :: RkpqBatch

            associate ( &
                  NCholesky => Chol2Vecs%NVecs, &
                  NSubsets => Chol2Vecs%NSubsets, &
                  ShellPairs => Chol2Vecs%ShellPairs, &
                  ShellPairLoc => Chol2Vecs%ShellPairLoc, &
                  ShellPairDim => Chol2Vecs%ShellPairDim, &
                  SubsetDim => Chol2Vecs%SubsetDim, &
                  SubsetBounds => Chol2Vecs%SubsetBounds &
                  )
                  ThisImage = this_image()
                  Y = ThisImage
                  MaxSubsetDim = maxval(SubsetDim)
                  allocate(Xgpq(NGrid, MaxSubsetDim))
                  if (QuadraticMemory) then
                        ldR = 0
                        call chol2_AllocWorkspace(Wabrs, Chol2Vecs)
                        allocate(RkpqBatch(NCholesky, MaxSubsetDim))
                  else
                        ldR = size(Rkpq, dim=1)
                  end if
                  XRgk = ZERO
                  do X = 1, NSubsets(1)
                        L = X + (Y - 1) * NSubsets(1)
                        Npq = SubsetDim(L)
                        !
                        ! Collocation matrices X(g,pq) for the current subset
                        ! of orbital pair indices pq. These need to be precomputed
                        ! to enable fast matrix multiplication.
                        !
                        if (AOBasis%SpherAO) then
                              associate ( &
                                    NAO => AOBasis%NAOSpher, &
                                    ShellLoc => AOBasis%ShellLocSpher, &
                                    NAngFunc => AOBasis%NAngFuncSpher, &
                                    ShellParamsIdx => AOBasis%ShellParamsIdx &
                                    )
                                    call thc_Xgpq(Xgpq, Xgp, SubsetBounds(:, L), NGrid, Npq, &
                                          ShellPairs, ShellPairLoc, ShellPairDim, ShellLoc, ShellParamsIdx, &
                                          NAngFunc, NAO)                                    
                              end associate
                        else
                              associate ( &
                                    NAO => AOBasis%NAOCart, &
                                    ShellLoc => AOBasis%ShellLocCart, &
                                    NAngFunc => AOBasis%NAngFuncCart, &
                                    ShellParamsIdx => AOBasis%ShellParamsIdx &
                                    )
                                    call thc_Xgpq(Xgpq, Xgp, SubsetBounds(:, L), NGrid, Npq, &
                                          ShellPairs, ShellPairLoc, ShellPairDim, ShellLoc, ShellParamsIdx, &
                                          NAngFunc, NAO)
                              end associate
                        end if
                        !
                        ! XR(1:NGrid,1:NCholesky) = 2 * X(1:NGrid,1:Npq)*R(1:NCholesky,1:Npq)**T
                        !
                        ! Note the scaling factor of 2. This takes into account the permutational symmetry
                        ! Sum(pq) X(g,pq)*R(k,pq) = 2 * Sum(p>q) X(g,pq)*R(k,pq) + diagonal terms
                        ! The diagonal terms of X(g,pq) are scaled by 1/2.
                        !
                        if (QuadraticMemory) then
                              call chol2_FullDimVectors_Batch(RkpqBatch, Wabrs, Chol2Vecs%Inv_L, L, &
                                    Chol2Vecs, AOBasis, Chol2Params)
                              call real_abT_x(XRgk, NGrid, Xgpq, NGrid, RkpqBatch, NCholesky, &
                                    NGrid, NCholesky, Npq, TWO, ONE)      
                        else
                              call real_abT_x(XRgk, NGrid, Xgpq, NGrid, Rkpq(:, :, X), ldR, &
                                    NGrid, NCholesky, Npq, TWO, ONE)
                        end if
                  end do
                  call co_sum(XRgk, result_image=1)
                  sync all
            end associate
      end subroutine thc_XR


      subroutine thc_S(Sgh, Xgp, NGrid)
            real(F64), dimension(:, :), intent(out) :: Sgh
            real(F64), dimension(:, :), intent(in)  :: Xgp
            integer, intent(in)                     :: NGrid

            integer :: ldS, ldX, NAO
            integer :: g, h

            ldS = size(Sgh, dim=1)
            ldX = size(Xgp, dim=1)
            NAO = size(Xgp, dim=2)
            call real_abT_x(Sgh, ldS, Xgp, ldX, Xgp, ldX, NGrid, NGrid, NAO, ONE, ZERO)
            do h = 1, NGrid
                  do g = 1, NGrid
                        Sgh(g, h) = Sgh(g, h)**2
                  end do
            end do
      end subroutine thc_S


      subroutine thc_S_lower(Sgh, Xgp, NGrid)
            !
            ! Compute the lower triangle of the overlap metric matrix
            ! S(g,h) = (Sum(p) X(g,p)*X(h,p))**2 for 1 <= h <= g <= NGrid
            !
            real(F64), dimension(:, :), intent(inout) :: Sgh
            real(F64), dimension(:, :), intent(in)    :: Xgp
            integer, intent(in)                       :: NGrid

            integer :: ldS, ldX, NAO
            integer :: g, h

            ldS = size(Sgh, dim=1)
            ldX = size(Xgp, dim=1)
            NAO = size(Xgp, dim=2)
            call real_aaT_lower_x(Sgh, ldS, Xgp, ldX, NGrid, NAO)
            !$omp parallel do schedule(guided) private(g, h)
            do h = 1, NGrid
                  do g = h, NGrid
                        Sgh(g, h) = Sgh(g, h)**2
                  end do
            end do
            !$omp end parallel do
      end subroutine thc_S_lower


      subroutine thc_normalize_Xgp(Xgp)
            !
            ! Normalize rows of the collocation matrix to unit Euclidean norm
            ! as in Ref. 1:
            !
            ! X(g,p) <- X(g,p) / Sqrt(Sum(q) X(g,q)**2)
            !
            ! The sum of squares cannot be zero because grid points where all
            ! atomic orbitals vanish were screened out during Becke grid
            ! generation:
            !
            ! Max(p) |Phi_p(r_g)|**2 > PhiSquaredThresh
            !
            ! 1. Robert M. Parrish, Edward G. Hohenstein, Todd J. Martinez,
            !    and C. David Sherrill, Tensor hypercontraction. II. Least-squares
            !    renormalization, J. Chem. Phys. 137, 224106 (2012);
            !    doi: 10.1063/1.4768233
            !
            real(F64), dimension(:, :), intent(inout) :: Xgp
            
            integer :: NAO, NGrid
            integer :: p, g
            real(F64), dimension(:), allocatable :: N
            
            NGrid = size(Xgp, dim=1)
            NAO = size(Xgp, dim=2)
            allocate(N(NGrid))
            !
            ! Numerically stable evaluation of L2 norm
            !
            N = norm2(Xgp, dim=2)
            !$omp parallel do private(g)
            do g = 1, NGrid
                  N(g) = ONE / N(g)
            end do
            !$omp end parallel do
            !$omp parallel do private(p)
            do p = 1, NAO
                  Xgp(:, p) = N(:) * Xgp(:, p)
            end do
            !$omp end parallel do
      end subroutine thc_normalize_Xgp


      subroutine thc_Xgpq(Xgpq, Xgp, SubsetBounds, NPoints, Npq, &
            ShellPairs, ShellPairLoc, ShellPairDim, ShellLoc, ShellParamsIdx, &
            NAngFunc, NAO)
            !
            ! Generate products of collocation vectors with compound
            ! orbital index pq, see Eq. 22 in Ref. 1
            !
            ! X(g,pq) = X(g,p) * X(x,q)         p>=q
            !
            ! where g is the grid point, p and q are orbital indices, and
            ! the compound index pq refers to nonredundant orbital pairs
            ! p>=q. The index pq is compatible with the pq of the Cholesky vectors.
            ! The arrray X(g,pq) can be matrix multiplied with Cholesky vectors
            ! using efficient linear algebra subroutines.
            !
            ! The array SubsetBounds defines the current shell pair subset
            !
            ! SubsetBounds(1) <= Included shell pairs <= SubsetBounds(2)
            !
            ! Xgpq is computed in subsets in order to avoid keeping in
            ! memory the whole three-index array.
            !
            ! 1. Robert M. Parrish, Edward G. Hohenstein, Todd J. Martinez,
            !    and C. David Sherrill, Tensor hypercontraction. II. Least-squares
            !    renormalization, J. Chem. Phys. 137, 224106 (2012); doi: 10.1063/1.4768233
            !
            real(F64), dimension(NPoints, Npq), intent(out)    :: Xgpq
            real(F64), dimension(NPoints, NAO), intent(in)     :: Xgp
            integer, dimension(2), intent(in)                  :: SubsetBounds
            integer, intent(in)                                :: NPoints
            integer, intent(in)                                :: Npq
            integer, dimension(:, :), intent(in)               :: ShellPairs
            integer, dimension(:, :), intent(in)               :: ShellPairLoc
            integer, dimension(:), intent(in)                  :: ShellPairDim
            integer, dimension(:), intent(in)                  :: ShellLoc
            integer, dimension(:), intent(in)                  :: ShellParamsIdx
            integer, dimension(:), intent(in)                  :: NAngFunc
            integer, intent(in)                                :: NAO

            integer :: ShAB, LocAB, Nab, pq0, pq1, p0, p1, q0, q1
            integer :: ShA, ShellParamsA, Na, LocA
            integer :: ShB, ShellParamsB, Nb, LocB

            !$omp parallel do schedule(guided) &
            !$omp default(shared) &
            !$omp private(ShA, Na, ShellParamsA, LocA) &
            !$omp private(ShB, Nb, ShellParamsB, LocB) &
            !$omp private(Nab, LocAB) &
            !$omp private(pq0, pq1, p0, p1, q0, q1) &
            !$omp private(ShAB)
            do ShAB = SubsetBounds(1), SubsetBounds(2)
                  LocAB = ShellPairLoc(CHOL2_SUBSET_STORAGE, ShAB)
                  Nab = ShellPairDim(ShAB)
                  pq0 = LocAB
                  pq1 = LocAB + Nab - 1
                  
                  ShA = ShellPairs(1, ShAB)
                  ShellParamsA = ShellParamsIdx(ShA)
                  Na = NAngFunc(ShellParamsA)
                  LocA = ShellLoc(ShA)
                  p0 = LocA
                  p1 = LocA + Na - 1
                  
                  ShB = ShellPairs(2, ShAB)
                  ShellParamsB = ShellParamsIdx(ShB)
                  Nb = NAngFunc(ShellParamsB)
                  LocB = ShellLoc(ShB)
                  q0 = LocB
                  q1 = LocB + Nb - 1

                  if (ShA /= ShB) then
                        call thc_Xgpq_ab(Xgpq(:, pq0:pq1), Xgp(:, p0:p1), Xgp(:, q0:q1), Na, Nb, NPoints)
                  else
                        call thc_Xgpq_aa(Xgpq(:, pq0:pq1), Xgp(:, p0:p1), Na, NPoints)
                  end if
            end do
            !$omp end parallel do
      end subroutine thc_Xgpq


      subroutine thc_Xgpq_ab(Xgpq, Xgp, Xgq, Np, Nq, NPoints)
            !
            ! ShA /= ShB
            ! ShC /= ShD
            !
            real(F64), dimension(NPoints, Np, Nq), intent(out) :: Xgpq
            real(F64), dimension(NPoints, Np), intent(in)      :: Xgp
            real(F64), dimension(NPoints, Nq), intent(in)      :: Xgq
            integer, intent(in)                                :: Np
            integer, intent(in)                                :: Nq
            integer, intent(in)                                :: NPoints
            
            integer :: p, q

            do q = 1, Nq
                  do p = 1, Np
                        Xgpq(:, p, q) = Xgp(:, p) * Xgq(:, q)
                  end do
            end do
      end subroutine thc_Xgpq_ab


      subroutine thc_Xgpq_aa(Xgpq, Xgp, Np, NPoints)
            !
            ! ShA == ShB
            !
            real(F64), dimension(NPoints, (Np*(Np+1))/2), intent(out) :: Xgpq
            real(F64), dimension(NPoints, Np), intent(in)             :: Xgp
            integer, intent(in)                                       :: Np
            integer, intent(in)                                       :: NPoints
            
            integer :: p, q, pq

            pq = 1
            do q = 1, Np
                  !
                  ! Diagonal
                  !
                  p = q
                  Xgpq(:, pq) = (ONE/TWO)*Xgp(:, p)**2
                  pq = pq + 1
                  !
                  ! Off-diagonal
                  !
                  do p = q + 1, Np
                        Xgpq(:, pq) = Xgp(:, p) * Xgp(:, q)                        
                        pq = pq + 1
                  end do
            end do
      end subroutine thc_Xgpq_aa


      subroutine thc_LocalChol_Pivots(X, Y, Z, NGrid, AtomGridLoc, AOBasis, &
            QRThreshLocal, PhiSquaredThresh)
            !
            ! Prune each atom-centered grid block independently on image 1
            ! using pivoted Cholesky decomposition of the local metric S.
            !
            real(F64), dimension(:), intent(inout) :: X
            real(F64), dimension(:), intent(inout) :: Y
            real(F64), dimension(:), intent(inout) :: Z
            integer, intent(inout)                 :: NGrid
            integer, dimension(:, :), intent(in)   :: AtomGridLoc
            type(TAOBasis), intent(in)             :: AOBasis
            real(F64), intent(in)                  :: QRThreshLocal
            real(F64), intent(in)                  :: PhiSquaredThresh

            integer :: NAtoms, NNonEmptyAtoms, NAO
            integer :: a, g0, g1, M, MaxM
            integer :: NPivotsA, NGridLocal
            integer :: Percentage
            real(F64) :: PivotThresh, t_Local
            type(TClock) :: timer_Local
            real(F64), dimension(:, :), allocatable :: Sgh
            integer, dimension(:), allocatable :: Pivots
            real(F64), dimension(:), allocatable :: Xp, Yp, Zp

            if (this_image() /= 1) return

            NAtoms = size(AtomGridLoc, dim=2)
            NNonEmptyAtoms = 0
            MaxM = 0
            do a = 1, NAtoms
                  M = AtomGridLoc(2, a) - AtomGridLoc(1, a) + 1
                  if (M > 0) then
                        NNonEmptyAtoms = NNonEmptyAtoms + 1
                        MaxM = max(MaxM, M)
                  end if
            end do
            if (NNonEmptyAtoms <= 1) return

            call clock_start(timer_Local)
            NAO = AOBasis%NAOSpher
            PivotThresh = QRThreshLocal**2

            allocate(Sgh(MaxM, MaxM))
            allocate(Pivots(MaxM))
            allocate(Xp(MaxM))
            allocate(Yp(MaxM))
            allocate(Zp(MaxM))

            NGridLocal = 0
            do a = 1, NAtoms
                  g0 = AtomGridLoc(1, a)
                  g1 = AtomGridLoc(2, a)
                  M = g1 - g0 + 1
                  if (M <= 0) cycle
                  call thc_LocalChol_Block(Xp, Yp, Zp, NPivotsA, Sgh, Pivots, &
                        X(g0:g1), Y(g0:g1), Z(g0:g1), M, NAO, AOBasis, &
                        PivotThresh, PhiSquaredThresh)
                  X(NGridLocal+1:NGridLocal+NPivotsA) = Xp(1:NPivotsA)
                  Y(NGridLocal+1:NGridLocal+NPivotsA) = Yp(1:NPivotsA)
                  Z(NGridLocal+1:NGridLocal+NPivotsA) = Zp(1:NPivotsA)
                  NGridLocal = NGridLocal + NPivotsA
            end do

            t_Local = clock_readwall(timer_Local)
            Percentage = nint(100.0_F64 * real(NGrid - NGridLocal, F64) &
                  / real(NGrid, F64))
            call blankline()
            call msg("Local pruning within atoms", underline=.true.)
            call msg("QR relative pivot threshold Eps=" // str(QRThreshLocal, d=1))
            call msg("Cholesky absolute pivot threshold Eps**2=" &
                  // str(PivotThresh, d=1))
            call msg("Discarded " // str(NGrid - NGridLocal) // " of " &
                  // str(NGrid) // " points (" // str(Percentage) // "%)")
            call msg("Average " // str(NGridLocal / NAtoms) &
                  // " remaining points per atom")
            call msg("Local pruning completed in " // str(t_Local, d=1) &
                  // " seconds")
            NGrid = NGridLocal
      end subroutine thc_LocalChol_Pivots


      subroutine thc_LocalChol_Block(Xp, Yp, Zp, NPivots, Sgh, Pivots, &
            Xa, Ya, Za, M, NAO, AOBasis, PivotThresh, PhiSquaredThresh)
            !
            ! Select pivots of an atomic block of M grid points using
            ! LAPACK pivoted Cholesky on S(g,h) = (Sum(p) X(g,p)*X(h,p))**2.
            !
            real(F64), dimension(:), intent(out)      :: Xp
            real(F64), dimension(:), intent(out)      :: Yp
            real(F64), dimension(:), intent(out)      :: Zp
            integer, intent(out)                      :: NPivots
            real(F64), dimension(:, :), intent(inout) :: Sgh
            integer, dimension(:), intent(inout)      :: Pivots
            real(F64), dimension(M), intent(in)       :: Xa
            real(F64), dimension(M), intent(in)       :: Ya
            real(F64), dimension(M), intent(in)       :: Za
            integer, intent(in)                       :: M
            integer, intent(in)                       :: NAO
            type(TAOBasis), intent(in)                :: AOBasis
            real(F64), intent(in)                     :: PivotThresh
            real(F64), intent(in)                     :: PhiSquaredThresh

            real(F64), dimension(:, :), allocatable :: Xgp
            real(F64) :: MaxPhi2
            integer :: ldS, NAOActive, p, g, idx

            if (M == 1) then
                  NPivots = 1
                  Xp(1) = Xa(1)
                  Yp(1) = Ya(1)
                  Zp(1) = Za(1)
                  return
            end if

            allocate(Xgp(M, NAO))
            call gridfunc_Orbitals(Xgp, Xa, Ya, Za, M, NAO, AOBasis)
            !
            ! Every point surviving becke_RemoveDistantPoints satisfies
            ! Max(p) |Phi_p(r_g)|**2 > PhiSquaredThresh, so NAOActive >= 1
            ! and every row of Xgp(:, 1:NAOActive) has nonzero norm.
            !
            NAOActive = 0
            do p = 1, NAO
                  MaxPhi2 = ZERO
                  do g = 1, M
                        MaxPhi2 = max(MaxPhi2, Xgp(g, p)**2)
                  end do
                  if (MaxPhi2 > PhiSquaredThresh) then
                        NAOActive = NAOActive + 1
                        if (NAOActive < p) then
                              Xgp(:, NAOActive) = Xgp(:, p)
                        end if
                  end if
            end do
            if (NAOActive < 1) then
                  call msg("Internal error in thc_LocalChol_Block: " // &
                        "no active atomic orbitals above PhiSquaredThresh", &
                        MSG_ERROR)
                  error stop
            end if

            call thc_normalize_Xgp(Xgp(:, 1:NAOActive))
            call thc_S_lower(Sgh, Xgp(:, 1:NAOActive), M)
            deallocate(Xgp)

            ldS = size(Sgh, dim=1)
            call real_PivotedCholeskyPivots(Pivots, NPivots, Sgh, ldS, M, &
                  PivotThresh)
            do g = 1, NPivots
                  idx = Pivots(g)
                  Xp(g) = Xa(idx)
                  Yp(g) = Ya(idx)
                  Zp(g) = Za(idx)
            end do
      end subroutine thc_LocalChol_Block


      subroutine thc_Chol_Pivots(X, Y, Z, NGrid, NGridReduced, AOBasis, QRThresh, &
            QRThreshReduced, BlockDim, MaxNTentative)
            !
            ! Perform grid pruning by the Cholesky decomposition of
            !
            ! S(g,h) = Sum(pq) X(g,pq)X(h,pq)
            !
            ! The pivots of S correspond to the linearly independent columns
            ! of X(g,pq) in rank-revealing QR decomposition of X (Ref. 1).
            ! The matrix S for the parent grid is too big to be kept in memory
            ! so it's recomputed on the fly (M. Lesiuk, private communication).
            ! The Cholesky decomposition of S is equivalent to the pivot-only
            ! first step of the algorithm of Koch et al. (Ref. 2). The grid
            ! points below the pivot threshold are removed by dynamic
            ! reallocation of arrays between macro iterations of Cholesky.
            !
            ! This algorithm only generates pivots and full Cholesky vectors
            ! are never computed.
            !
            ! 1. Robert M. Parrish, Edward G. Hohenstein, Todd J. Martinez,
            !    and C. David Sherrill, Tensor hypercontraction. II. Least-squares
            !    renormalization, J. Chem. Phys. 137, 224106 (2012); doi: 10.1063/1.4768233
            !
            ! 2. S.D. Folkestad, E.F. Kjonstad, and H. Koch.,
            !    An efficient algorithm for Cholesky decomposition of electron
            !    repulsion integrals, J. Chem. Phys. 150, 194112 (2019);
            !    doi: 10.1063/1.5083802
            !
            ! 3. Devin A. Matthews, Improved Grid Optimization and
            !    Fitting in Least Squares Tensor Hypercontraction
            !    J. Chem. Theory Comput. 16, 1382 (2020);
            !    doi: 10.1021/acs.jctc.9b01205
            !
            real(F64), dimension(:), allocatable, intent(inout) :: X
            real(F64), dimension(:), allocatable, intent(inout) :: Y
            real(F64), dimension(:), allocatable, intent(inout) :: Z
            integer, intent(inout)                              :: NGrid
            integer, intent(out)                                :: NGridReduced            
            type(TAOBasis), intent(in)                          :: AOBasis
            real(F64), intent(in)                               :: QRThresh
            real(F64), intent(in)                               :: QRThreshReduced
            integer, intent(in)                                 :: BlockDim
            integer, intent(in)                                 :: MaxNTentative

            integer :: NPivots, NCandidates, NAO, NPivotsReduced
            real(F64) :: PivotThresh, PivotThreshReduced
            real(F64), dimension(:), allocatable :: D
            real(F64), dimension(:, :), allocatable :: Xgp
            real(F64), dimension(:), allocatable :: XhJ, YhJ, ZhJ
            integer :: b, MaxIters, J
            type(TCompressedVecs), dimension(:), allocatable :: V
            logical :: Converged
            type(TClock) :: timer_Chol, timer_Iter, timer_NextBlock, timer_Compress
            real(F64) :: t_Chol, t_Iter, t_Xgp, t_NextBlock, t_Compress
            real(F64) :: Dmax
            integer :: MaxJ
            real(F64) :: MemoryMB
            integer :: Percentage
            character(:), allocatable :: line
            integer :: ThisImage

            ThisImage = this_image()
            if (ThisImage == 1) then
                  call clock_start(timer_Chol)
                  if (AOBasis%SpherAO) then
                        NAO = AOBasis%NAOSpher
                  else
                        NAO = AOBasis%NAOCart
                  end if
                  call blankline()
                  call msg("Pivoted Cholesky decomposition with on-the-fly generation of matrix S", underline=.true.)
                  call msg("QR relative pivot threshold Eps=" // str(QRThresh,d=1))
                  if (QRThreshReduced > ZERO) call msg("QR relative pivot threshold (reduced grid) Eps=" // str(QRThreshReduced,d=1))
                  call msg("Block dimension: " // str(BlockDim) // " Cholesky vectors per macro iteration")
                  call msg("Max number of tentative pivots processed at once: " // &
                        str(MaxNTentative))
                  call msg("Starting from Becke grid composed of " // str(NGrid) // " points")
                  !
                  ! Due to normalization of Xgp, the initial diagonals are exactly equal to 1.0.
                  !
                  allocate(D(NGrid))
                  D = ONE
                  NCandidates = NGrid
                  !
                  ! QRThresh is the rank-revealing QR decomposition threshold
                  ! Eps defined in Section 1 of Ref. 2.
                  ! QRThresh is translated into PivotThresh of the Cholesky
                  ! decomposition. See the definition of
                  ! "function prune_grid" in the supplementary info of Ref. 3.
                  !
                  PivotThresh = QRThresh**2
                  if (QRThreshReduced > ZERO) then
                        PivotThreshReduced = QRThreshReduced**2
                  else
                        PivotThreshReduced = -ONE
                  end if
                  call msg("Cholesky absolute pivot threshold Eps**2=" // str(PivotThresh,d=1))
                  if (QRThreshReduced > ZERO) call msg("Cholesky absolute pivot threshold (reduced grid) Eps**2=" &
                        // str(PivotThreshReduced,d=1))
                  MaxIters = NCandidates / BlockDim
                  if (modulo(NCandidates, BlockDim) > 0) MaxIters = MaxIters + 1
                  allocate(XhJ(NCandidates))
                  allocate(YhJ(NCandidates))
                  allocate(Zhj(NCandidates))
                  allocate(V(MaxIters))
                  t_Xgp = ZERO
                  t_NextBlock = ZERO
                  t_Compress = ZERO
                  Converged = .false.
                  NPivots = 0
                  NPivotsReduced = 0
                  call blankline()
                  call toprule()
                  line = lfield("#", 5) // lfield("Dmax", 12) // lfield("Memory (MB)",15) //  &
                        lfield("NPivots", 12) // lfield("%", 5) // lfield("Time", 12)
                  call msg(line)
                  call midrule()
                  do b = 1, MaxIters
                        call clock_start(timer_Iter)
                        allocate(Xgp(NCandidates, NAO))
                        call gridfunc_Orbitals(Xgp, X, Y, Z, NCandidates, NAO, AOBasis)
                        call thc_normalize_Xgp(Xgp)
                        t_Xgp = t_Xgp + clock_readwall(timer_Iter)
                        !
                        ! Generate a batch of J <= BlockDim Cholesky vectors.
                        ! If on exit J < BlockDim then all remaining residuals are below
                        ! the pivot threshold and convergence is achieved.
                        !
                        MaxJ = min(BlockDim, size(XhJ)-NPivots)
                        call clock_start(timer_NextBlock)
                        call thc_Chol_NextBlock(V, XhJ, YhJ, ZhJ, J, NPivotsReduced, D, X, Y, Z, NPivots, Xgp, &
                              NCandidates, BlockDim, MaxNTentative, PivotThresh, PivotThreshReduced, NAO, MaxJ)
                        t_NextBlock = t_NextBlock + clock_readwall(timer_NextBlock)
                        NPivots = NPivots + J
                        MemoryMB = (storage_size(Xgp,kind=I64)*(NCandidates*NAO+NCandidates*NPivots)) &
                              / (8.0_F64*1024.0_F64*1024.0_F64)
                        !
                        ! Remove points corresponding to diagonal elements
                        ! below the pivot threshold. Reallocate arrays to new size.
                        ! This is a crucial part of the two-step Cholesky algorithm
                        ! of Koch et al. which lowers memory and computational cost.
                        !
                        call clock_start(timer_Compress)
                        call thc_Chol_Compress(Dmax, X, Y, Z, D, V, NCandidates, NPivots, &
                              BlockDim, PivotThresh)
                        t_Compress = t_Compress + clock_readwall(timer_Compress)
                        deallocate(Xgp)
                        t_Iter = clock_readwall(timer_Iter)
                        Percentage = nint(100*(real(NGrid-NCandidates,F64)/real(NGrid,F64)))
                        line = lfield(str(b), 5) // lfield(str(Dmax,d=1), 12) // lfield(str(MemoryMB,d=1),15) // &
                              lfield(str(NPivots), 12) // lfield(str(Percentage), 5) // lfield(str(t_Iter,d=1), 12)
                        call msg(line)
                        if (NCandidates == 0) then
                              Converged = .true.
                              exit
                        end if
                  end do
                  call midrule()
                  if (Converged) then
                        call msg("Rank-revealing decomposition converged with " // str(NPivots) // " pivots")
                        call msg("Average " // str(NPivots/AOBasis%NAtoms) // " points per atom")
                        call msg("NGridTHC/NAO=" // str(real(NPivots,F64)/NAO, d=1))
                        if (QRThreshReduced > ZERO) then
                              call msg("Reduced grid: " // str(NPivotsReduced) // " pivots")
                              call msg("Reduced grid: " // "NGridTHC/NAO=" // str(real(NPivotsReduced,F64)/NAO, d=1))
                        end if
                  else
                        call msg("Cholesky decomposistion failed to converge", MSG_ERROR)
                        error stop
                  end if
                  NGrid = NPivots
                  if (QRThreshReduced > ZERO) then
                        NGridReduced = NPivotsReduced
                  else
                        NGridReduced = NGrid
                  end if
                  t_Chol = clock_readwall(timer_Chol)
                  call msg("Total time " // str(t_Chol,d=1) // " seconds")
                  call blankline()
                  call msg("Detailed timings", underline=.true.)
                  call msg(lfield("Orbital values Xgp", 35) // str(t_Xgp,d=1))
                  call msg(lfield("Overlap matrix S + Cholesky vecs", 35) // str(t_NextBlock,d=1))
                  call msg(lfield("Reallocation", 35) // str(t_Compress,d=1))
                  call blankline()
                  deallocate(X, Y, Z)
                  allocate(X(NGrid), Y(NGrid), Z(NGrid))
                  X(:) = Xhj(1:NGrid)
                  Y(:) = Yhj(1:NGrid)
                  Z(:) = Zhj(1:NGrid)
            end if
            call co_broadcast(NGrid, source_image=1)
            if (ThisImage /= 1) then
                  deallocate(X, Y, Z)
                  allocate(X(NGrid), Y(NGrid), Z(NGrid))
            end if
            call co_broadcast(X, source_image=1)
            call co_broadcast(Y, source_image=1)
            call co_broadcast(Z, source_image=1)
            sync all
      end subroutine thc_Chol_Pivots


      subroutine thc_Chol_NextBlock(V, XhJ, YhJ, ZhJ, J, NPivotsReduced, D, X, Y, Z, NPivots, Xgp, &
            NCandidates, BlockDim, MaxNTentative, PivotThresh, PivotThreshReduced, NAO, MaxJ)
            !
            ! Generate a block of J <= MaxJ Cholesky vectors of
            !
            ! R(g,h) = S(g,h) - Sum(k) L(k,g)*L(k,h)
            !
            ! The pivot hJ is the candidate with the largest diagonal
            ! D(g) = R(g,g). The rows R(:,h) are computed in advance for
            ! a panel of tentative pivots: the candidates with the largest
            ! D at the time the panel is opened. A single matrix
            ! multiplication per stored block subtracts the existing
            ! Cholesky vectors from all rows of the panel.
            !
            ! A row is used only if its point becomes the pivot, so
            ! the sequence of pivots does not depend on MaxNTentative.
            ! The panel is closed when the pivot is outside of it.
            !
            type(TCompressedVecs), dimension(:), intent(inout)          :: V
            real(F64), dimension(:), intent(inout)                      :: XhJ
            real(F64), dimension(:), intent(inout)                      :: YhJ
            real(F64), dimension(:), intent(inout)                      :: ZhJ
            integer, intent(out)                                        :: J
            integer, intent(inout)                                      :: NPivotsReduced
            real(F64), dimension(NCandidates), intent(inout)            :: D
            real(F64), dimension(NCandidates), intent(in)               :: X
            real(F64), dimension(NCandidates), intent(in)               :: Y
            real(F64), dimension(NCandidates), intent(in)               :: Z
            integer, intent(in)                                         :: NPivots
            real(F64), dimension(NCandidates, NAO), intent(in)          :: Xgp
            integer, intent(in)                                         :: NCandidates
            integer, intent(in)                                         :: BlockDim
            integer, intent(in)                                         :: MaxNTentative
            real(F64), intent(in)                                       :: PivotThresh
            real(F64), intent(in)                                       :: PivotThreshReduced
            integer, intent(in)                                         :: NAO
            integer, intent(in)                                         :: MaxJ

            integer :: k, t, g, hJ, NTentative, J0
            real(F64) :: DhJ
            integer :: b, NBlocks, CurrentBlock
            real(F64), dimension(:, :), allocatable :: RgT, XTp, LJT
            integer, dimension(:), allocatable :: Tentative, CandidateToTentative
            !
            ! Allocate storage space for the next block of Cholesky vectors
            !
            NBlocks = NPivots / BlockDim
            CurrentBlock = NBlocks + 1
            if (allocated(V(CurrentBlock)%L)) then
                  call msg("Error on entry to thc_Chol_NextBlock: invalid number of blocks", MSG_ERROR)
                  error stop
            end if
            allocate(V(CurrentBlock)%L(BlockDim, NCandidates))
            allocate(RgT(NCandidates, MaxNTentative))
            allocate(XTp(MaxNTentative, NAO))
            allocate(LJT(BlockDim, MaxNTentative))
            allocate(Tentative(MaxNTentative))
            !
            ! CandidateToTentative(g) is the position of candidate g in
            ! Tentative, zero if g is not a tentative pivot.
            !
            allocate(CandidateToTentative(NCandidates))
            !
            ! J is the counter of Cholesky vectors
            ! in the new block
            !
            J = 0
            do while (J < MaxJ)
                  call thc_Chol_TentativePivots(Tentative, NTentative, D, &
                        min(MaxNTentative, MaxJ-J), PivotThresh)
                  if (NTentative == 0) exit
                  J0 = J
                  !
                  ! RgT(g,t) <- S(g,Tentative(t)), g is arbitrary
                  !
                  do t = 1, NTentative
                        XTp(t, :) = Xgp(Tentative(t), :)
                  end do
                  call real_abT_x(RgT, NCandidates, Xgp, NCandidates, XTp, &
                        MaxNTentative, NCandidates, NTentative, NAO)
                  !$omp parallel do private(t)
                  do t = 1, NTentative
                        RgT(:, t) = RgT(:, t)**2
                  end do
                  !$omp end parallel do
                  !
                  ! Subtract the contribution of the existing Cholesky vectors
                  !
                  ! RgT(g,t) <- RgT(g,t) - Sum(k=1,NPivots+J0) L(k,g)*L(k,Tentative(t))
                  !
                  do b = 1, NBlocks
                        do t = 1, NTentative
                              LJT(:, t) = V(b)%L(:, Tentative(t))
                        end do
                        call real_aTb_x(RgT, NCandidates, V(b)%L, BlockDim, LJT, BlockDim, &
                              NCandidates, NTentative, BlockDim, alpha=-ONE, beta=ONE)
                  end do
                  if (J0 > 0) then
                        do t = 1, NTentative
                              LJT(1:J0, t) = V(CurrentBlock)%L(1:J0, Tentative(t))
                        end do
                        call real_aTb_x(RgT, NCandidates, V(CurrentBlock)%L, BlockDim, &
                              LJT, BlockDim, NCandidates, NTentative, J0, alpha=-ONE, beta=ONE)
                  end if
                  CandidateToTentative = 0
                  do t = 1, NTentative
                        CandidateToTentative(Tentative(t)) = t
                  end do
                  do k = 1, NTentative
                        hJ = maxloc(D, dim=1)
                        DhJ = D(hJ)
                        t = CandidateToTentative(hJ)
                        if (DhJ <= PivotThresh .or. t == 0) exit
                        J = J + 1
                        if (DhJ > PivotThreshReduced) then
                              NPivotsReduced = NPivots + J
                        end if
                        !
                        ! XYZ coordinates of the current pivot
                        !
                        XhJ(NPivots+J) = X(hJ)
                        YhJ(NPivots+J) = Y(hJ)
                        ZhJ(NPivots+J) = Z(hJ)
                        !
                        ! Cholesky vector J and the new diagonal
                        !
                        ! L(J,g) <- (RgT(g,t) - Sum(k=J0+1,J-1) L(k,g)*L(k,hJ)) / Sqrt(D(hJ))
                        ! D(g) <- D(g) - L(J,g)**2
                        !
                        ! RgT(g,t) includes the vectors which existed when the panel
                        ! was opened. The sum subtracts the vectors generated since then.
                        !
                        associate ( &
                              L => V(CurrentBlock)%L &
                              )
                              !$omp parallel do private(g)
                              do g = 1, NCandidates
                                    L(J, g) = (RgT(g, t) - dot_product(L(J0+1:J-1, g), &
                                          L(J0+1:J-1, hJ))) / Sqrt(DhJ)
                                    D(g) = D(g) - L(J, g)**2
                              end do
                              !$omp end parallel do
                        end associate
                        CandidateToTentative(hJ) = 0
                  end do
            end do
      end subroutine thc_Chol_NextBlock


      subroutine thc_Chol_TentativePivots(Tentative, NTentative, D, MaxNTentative, PivotThresh)
            !
            ! Select at most MaxNTentative candidates with the largest residual
            ! diagonals D(g) > PivotThresh, in decreasing order of D.
            ! Equal diagonals are ordered by the index, as in maxloc,
            ! so that the first element is the next pivot.
            !
            integer, dimension(:), intent(out)  :: Tentative
            integer, intent(out)                :: NTentative
            real(F64), dimension(:), intent(in) :: D
            integer, intent(in)                 :: MaxNTentative
            real(F64), intent(in)               :: PivotThresh

            real(F64), dimension(:), allocatable :: DWork
            integer :: t, h

            allocate(DWork, source=D)
            NTentative = 0
            do t = 1, MaxNTentative
                  h = maxloc(DWork, dim=1)
                  if (DWork(h) <= PivotThresh) exit
                  NTentative = NTentative + 1
                  Tentative(NTentative) = h
                  DWork(h) = -ONE
            end do
      end subroutine thc_Chol_TentativePivots


      subroutine thc_Chol_Compress(Dmax, X, Y, Z, D, V, NCandidates, NPivots, BlockDim, PivotThresh)
            real(F64), intent(out)                               :: Dmax
            real(F64), dimension(:), intent(inout)               :: X
            real(F64), dimension(:), intent(inout)               :: Y
            real(F64), dimension(:), intent(inout)               :: Z
            real(F64), dimension(:), intent(inout)               :: D
            type(TCompressedVecs), dimension(:), intent(inout)   :: V
            integer, intent(inout)                               :: NCandidates
            integer, intent(in)                                  :: NPivots
            integer, intent(in)                                  :: BlockDim
            real(F64), intent(in)                                :: PivotThresh

            integer :: g, b
            integer :: NCandidatesNew, NBlocks
            real(F64), dimension(:, :), allocatable :: T
            integer, dimension(:), allocatable :: Map

            allocate(Map(NCandidates))
            NCandidatesNew = 0
            Dmax = ZERO
            do g = 1, NCandidates
                  Dmax = max(Dmax, D(g))
                  if (D(g) > PivotThresh) then
                        NCandidatesNew = NCandidatesNew + 1
                        Map(NCandidatesNew) = g
                  end if
            end do
            NCandidates = NCandidatesNew
            if (NCandidates > 0) then
                  !
                  ! Move pivot candidates to the front
                  !
                  do g = 1, NCandidates
                        D(g) = D(Map(g))
                        X(g) = X(Map(g))
                        Y(g) = Y(Map(g))
                        Z(g) = Z(Map(g))
                  end do
                  !
                  ! Move pivot candidate columns to the front
                  ! and remove non-candidate columns from
                  ! the storage.
                  !
                  NBlocks = NPivots / BlockDim
                  do b = 1, NBlocks
                        call move_alloc(from=V(b)%L, to=T)
                        !
                        ! Reallocation of L with smaller number of columns saves memory
                        !
                        allocate(V(b)%L(BlockDim, NCandidates))
                        associate (LNew => V(b)%L)
                              !$omp parallel do private(g)
                              do g = 1, NCandidates
                                    LNew(:, g) = T(:, Map(g))
                              end do
                              !$omp end parallel do
                        end associate
                  end do
                  if (NBlocks >= 1) deallocate(T)                  
            end if
      end subroutine thc_Chol_Compress
end module TensorHypercontraction
