      SUBROUTINE bcktrn(Class,Nclass,Intake,Limit,Popul,Nyears,Nsimul,
     &                  Dauxil,Iauxil,Nauxil,perc,Nperc,Result,Al)
c
c  Class : year classes identifier of dimension Nclass + 1
c          identifier Class=(0, 3, 7) then 2 classes: [1,3] & [4,7]
c  Nclass: number of year classes
c  Intake: intake of Nsimul subjects from min.age:max.age=Nyears
c  Limit : intake limits: EAR1, EAR2, Al, UL1, UL2
c  Popul : population numbers per age
c  Nyears: number of years to calculate = max.age - min.age + 1
c  Nsimul: number of simulated individuals
c  Dauxil: auxiliary double precision vector
c  Iauxil: auxiliary integer vector
c  Nauxil: dimension of Dauxil & Iauxil = max. number of (years / class) x Nsimul
c  perc  : simulated individual population percentiles
c  Nperc : number of percentiles
c  sigmaW: within variation
c  lambda: Box-Cox parameter; (x^lambda-1)/lambda
c  Result: Resulting array(Nclass, Nperc+11) with mean per age and percentiles
c          and limits with corresponding percentages (2 x 5)
c  Al    : =0 if P50 < Limit(.,3) =1 if P50 >= Limit(.,3) per age
c
      INTEGER Class,Nclass,Nyears,Nsimul,Iauxil,Nauxil,
     &        Nperc,Al
      DOUBLE PRECISION Intake,Limit,Popul,Dauxil,perc,Result
      DIMENSION Class(Nclass+1),Intake(Nsimul,Nyears),Limit(Nyears,5),
     &          Popul(Nyears),Dauxil(Nauxil),Iauxil(Nauxil),
     &          perc(Nperc),Result(Nclass,Nperc+11),Al(Nyears)
c
c
c
      INTEGER Iyears,Iclass,Nyr,Iyr,Il,Iu,Naux,Iperc
      DOUBLE PRECISION Psum1,Psum2,Psum3,Psum4,Psum5,Pop,Popsum
c
      Iyears=0
c loop over classes
c
      DO 1000 Iclass=1,Nclass,1
        Nyr=Class(Iclass+1)-Class(Iclass)
        Naux=Nyr*Nsimul
        Psum1=0.D0
        Psum2=0.D0
        Psum3=0.D0
        Psum4=0.D0
        Psum5=0.D0
        Popsum=0.D0
c loop over years within classes
c
        DO 200 Iyr=1,Nyr,1
          Iyears=Iyears+1
          Il=(Iyr-1)*Nsimul+1
          Iu=Iyr*Nsimul
          Dauxil(Il:Iu)=Intake(1:Nsimul,Iyears)
c
c LIMITS  start
          Pop=Popul(Iyears)
          Popsum=Popsum+Pop
          IF (Limit(Iyears,1).GT.0.D0) THEN
            Iauxil(Il:Iu)=Dauxil(Il:Iu).LE.Limit(Iyears,1)
            Psum1=Psum1
     &           +(DFLOAT(SUM(Iauxil(Il:Iu)))/Nsimul)*Pop
          END IF 
          IF (Limit(Iyears,2).GT.0.D0) THEN
            Iauxil(Il:Iu)=Dauxil(Il:Iu).LE.Limit(Iyears,2)
            Psum2=Psum2
     &           +(DFLOAT(SUM(Iauxil(Il:Iu)))/Nsimul)*Pop
          END IF 
          IF (Limit(Iyears,3).GT.0.D0) THEN
            CALL DSORT(Dauxil(Il:Iu),Iauxil,Nsimul)
            IF (Dauxil(Il-1+Iauxil(NINT(0.5D0*Nsimul)))
     &           .LT.Limit(Iyears,3)) THEN
              Psum3=Psum3
              Al(Iyears)=0
            ELSE
              Psum3=Psum3+Pop
              Al(Iyears)=1
            END IF
          END IF
          IF (Limit(Iyears,4).GT.0.D0) THEN
            Iauxil(Il:Iu)=Dauxil(Il:Iu).GE.Limit(Iyears,4)
            Psum4=Psum4
     &           +(DFLOAT(SUM(Iauxil(Il:Iu)))/Nsimul)*Pop
          END IF 
          IF (Limit(Iyears,5).GT.0.D0) THEN
            Iauxil(Il:Iu)=Dauxil(Il:Iu).GE.Limit(Iyears,5)
            Psum5=Psum5
     &           +(DFLOAT(SUM(Iauxil(Il:Iu)))/Nsimul)*Pop
          END IF
c LIMITS  end
c
  200   CONTINUE      
c end loop years
c
c RESULT
c mean
        Result(Iclass,1)=SUM(Dauxil(1:Naux))/Naux
c percentiles 
        CALL DSORT(Dauxil,Iauxil,Naux)
        DO 300 Iperc=1,Nperc,1
          Result(Iclass,Iperc+1)
     &    =Dauxil(Iauxil(NINT(perc(Iperc)*Naux)))
  300   CONTINUE
c limits
        IF (Limit(Iyears,1).GT.0.D0) THEN
          Result(Iclass,Nperc+2)=Limit(Iyears-Nyr+1,1)
          Result(Iclass,Nperc+3)=100.D0*Psum1/Popsum
        END IF 
        IF (Limit(Iyears,2).GT.0.D0) THEN
          Result(Iclass,Nperc+4)=Limit(Iyears-Nyr+1,2)
          Result(Iclass,Nperc+5)=100.D0*Psum2/Popsum
        END IF 
        IF (Limit(Iyears,3).GT.0.D0) THEN
          Result(Iclass,Nperc+6)=Limit(Iyears-Nyr+1,3)
          IF ((0.D0.LT.Psum3/Popsum).AND.(Psum3/Popsum.LT.1.D0)) THEN
            Result(Iclass,Nperc+7)=2.D0
          ELSE
            Result(Iclass,Nperc+7)=Psum3/Popsum
          END IF
        END IF 
        IF (Limit(Iyears,4).GT.0.D0) THEN
          Result(Iclass,Nperc+8)=Limit(Iyears-Nyr+1,4)
          Result(Iclass,Nperc+9)=100.D0*Psum4/Popsum
        END IF 
        IF (Limit(Iyears,5).GT.0.D0) THEN
          Result(Iclass,Nperc+10)=Limit(Iyears-Nyr+1,5)
          Result(Iclass,Nperc+11)=100.D0*Psum5/Popsum
        END IF 
c        
 1000 CONTINUE
c end loop classes
c
      RETURN
      END


      Subroutine DSORT (XDONT, IRNGT, N)
! __________________________________________________________
!   MRGRNK = Merge-sort ranking of an array
!   For performance reasons, the first 2 passes are taken
!   out of the standard loop, and use dedicated coding.
! __________________________________________________________
! __________________________________________________________
      DOUBLE PRECISION, Dimension (N), Intent (In) :: XDONT
      Integer, Dimension (N), Intent (Out) :: IRNGT
! __________________________________________________________
      DOUBLE PRECISION XVALA, XVALB
!
      Integer, Dimension (SIZE(IRNGT)) :: JWRKT
      Integer :: LMTNA, LMTNC, IRNG1, IRNG2
      Integer :: NVAL, IIND, IWRKD, IWRK, IWRKF, JINDA, IINDA, IINDB
!
      NVAL = Min (SIZE(XDONT), SIZE(IRNGT))
      Select Case (NVAL)
      Case (:0)
         Return
      Case (1)
         IRNGT (1) = 1
         Return
      Case Default
         Continue
      End Select
!
!  Fill-in the index array, creating ordered couples
!
      Do IIND = 2, NVAL, 2
         If (XDONT(IIND-1) <= XDONT(IIND)) Then
            IRNGT (IIND-1) = IIND - 1
            IRNGT (IIND) = IIND
         Else
            IRNGT (IIND-1) = IIND
            IRNGT (IIND) = IIND - 1
         End If
      End Do
      If (Modulo(NVAL, 2) /= 0) Then
         IRNGT (NVAL) = NVAL
      End If
!
!  We will now have ordered subsets A - B - A - B - ...
!  and merge A and B couples into     C   -   C   - ...
!
      LMTNA = 2
      LMTNC = 4
!
!  First iteration. The length of the ordered subsets goes from 2 to 4
!
      Do
         If (NVAL <= 2) Exit
!
!   Loop on merges of A and B into C
!
         Do IWRKD = 0, NVAL - 1, 4
            If ((IWRKD+4) > NVAL) Then
               If ((IWRKD+2) >= NVAL) Exit
!
!   1 2 3
!
               If (XDONT(IRNGT(IWRKD+2)) <= XDONT(IRNGT(IWRKD+3))) Exit
!
!   1 3 2
!
               If (XDONT(IRNGT(IWRKD+1)) <= XDONT(IRNGT(IWRKD+3))) Then
                  IRNG2 = IRNGT (IWRKD+2)
                  IRNGT (IWRKD+2) = IRNGT (IWRKD+3)
                  IRNGT (IWRKD+3) = IRNG2
!
!   3 1 2
!
               Else
                  IRNG1 = IRNGT (IWRKD+1)
                  IRNGT (IWRKD+1) = IRNGT (IWRKD+3)
                  IRNGT (IWRKD+3) = IRNGT (IWRKD+2)
                  IRNGT (IWRKD+2) = IRNG1
               End If
               Exit
            End If
!
!   1 2 3 4
!
            If (XDONT(IRNGT(IWRKD+2)) <= XDONT(IRNGT(IWRKD+3))) Cycle
!
!   1 3 x x
!
            If (XDONT(IRNGT(IWRKD+1)) <= XDONT(IRNGT(IWRKD+3))) Then
               IRNG2 = IRNGT (IWRKD+2)
               IRNGT (IWRKD+2) = IRNGT (IWRKD+3)
               If (XDONT(IRNG2) <= XDONT(IRNGT(IWRKD+4))) Then
!   1 3 2 4
                  IRNGT (IWRKD+3) = IRNG2
               Else
!   1 3 4 2
                  IRNGT (IWRKD+3) = IRNGT (IWRKD+4)
                  IRNGT (IWRKD+4) = IRNG2
               End If
!
!   3 x x x
!
            Else
               IRNG1 = IRNGT (IWRKD+1)
               IRNG2 = IRNGT (IWRKD+2)
               IRNGT (IWRKD+1) = IRNGT (IWRKD+3)
               If (XDONT(IRNG1) <= XDONT(IRNGT(IWRKD+4))) Then
                  IRNGT (IWRKD+2) = IRNG1
                  If (XDONT(IRNG2) <= XDONT(IRNGT(IWRKD+4))) Then
!   3 1 2 4
                     IRNGT (IWRKD+3) = IRNG2
                  Else
!   3 1 4 2
                     IRNGT (IWRKD+3) = IRNGT (IWRKD+4)
                     IRNGT (IWRKD+4) = IRNG2
                  End If
               Else
!   3 4 1 2
                  IRNGT (IWRKD+2) = IRNGT (IWRKD+4)
                  IRNGT (IWRKD+3) = IRNG1
                  IRNGT (IWRKD+4) = IRNG2
               End If
            End If
         End Do
!
!  The Cs become As and Bs
!
         LMTNA = 4
         Exit
      End Do
!
!  Iteration loop. Each time, the length of the ordered subsets
!  is doubled.
!
      Do
         If (LMTNA >= NVAL) Exit
         IWRKF = 0
         LMTNC = 2 * LMTNC
!
!   Loop on merges of A and B into C
!
         Do
            IWRK = IWRKF
            IWRKD = IWRKF + 1
            JINDA = IWRKF + LMTNA
            IWRKF = IWRKF + LMTNC
            If (IWRKF >= NVAL) Then
               If (JINDA >= NVAL) Exit
               IWRKF = NVAL
            End If
            IINDA = 1
            IINDB = JINDA + 1
!
!   Shortcut for the case when the max of A is smaller
!   than the min of B. This line may be activated when the
!   initial set is already close to sorted.
!
!          IF (XDONT(IRNGT(JINDA)) <= XDONT(IRNGT(IINDB))) CYCLE
!
!  One steps in the C subset, that we build in the final rank array
!
!  Make a copy of the rank array for the merge iteration
!
            JWRKT (1:LMTNA) = IRNGT (IWRKD:JINDA)
!
            XVALA = XDONT (JWRKT(IINDA))
            XVALB = XDONT (IRNGT(IINDB))
!
            Do
               IWRK = IWRK + 1
!
!  We still have unprocessed values in both A and B
!
               If (XVALA > XVALB) Then
                  IRNGT (IWRK) = IRNGT (IINDB)
                  IINDB = IINDB + 1
                  If (IINDB > IWRKF) Then
!  Only A still with unprocessed values
                     IRNGT (IWRK+1:IWRKF) = JWRKT (IINDA:LMTNA)
                     Exit
                  End If
                  XVALB = XDONT (IRNGT(IINDB))
               Else
                  IRNGT (IWRK) = JWRKT (IINDA)
                  IINDA = IINDA + 1
                  If (IINDA > LMTNA) Exit! Only B still with unprocessed values
                  XVALA = XDONT (JWRKT(IINDA))
               End If
!
            End Do
         End Do
!
!  The Cs become As and Bs
!
         LMTNA = 2 * LMTNA
      End Do
!
      Return
      END SUBROUTINE


      SUBROUTINE GaussQ(mu,sigma,lambda,gaussi)
      DOUBLE PRECISION mu,sigma,lambda,gaussi
c
      INTEGER order
      PARAMETER(order=9)
      DOUBLE PRECISION Gpoint,Gweight,points
      DIMENSION Gpoint(order),Gweight(order),points(order)
c
      INTEGER Ncalls,Ipoint
      DOUBLE PRECISION sqrt2,gaustr,nci
      sqrt2=DSQRT(2.D0)
      Nnodes=order
c
c     determine required standard Gauss points and weights
c
      gaustr=0.D0
      Ncalls=0
 100  CALL GaussN(Nnodes,Gpoint,Gweight)
        Ncalls=Ncalls+1
        points(1:Nnodes)=mu+sqrt2*sigma*Gpoint(1:Nnodes)
c
        IF ((lambda*points(1)+1.D0).GT.0.D0) THEN
          IF (lambda.NE.0.D0) THEN
            gaussi=SUM(Gweight(1:Nnodes)
     $             *((lambda*points(1:Nnodes)+1.D0)**(1.D0/lambda)))
          ELSE
            gaussi=SUM(Gweight(1:Nnodes)*EXP(points(1:Nnodes)))
          END IF
        ELSE
          IF (Ncalls.EQ.1) THEN
c           find first positive value and determine truncated Gauss
            Ipoint=2
  200       IF ((lambda*points(Ipoint)+1.D0).GT.0.D0) THEN
              IF (lambda.NE.0.D0) THEN
                gaustr=SUM(Gweight(Ipoint:Nnodes)
     $                 *((lambda*points(Ipoint:Nnodes)+1.D0)
     $                  **(1.D0/lambda)))
              ELSE
                gaustr=SUM(Gweight(Ipoint:Nnodes)
     $                 *EXP(points(Ipoint:Nnodes)))
              END IF
            ELSE
              Ipoint=Ipoint+1
              IF (Ipoint.LE.Nnodes) THEN
                GO TO 200
              ELSE
                gaustr=-1.D0
              END IF
            END IF
          END IF
c           decrease number of Gauss points            
          Nnodes=Nnodes-1
          IF (Nnodes.GT.0) THEN
            GOTO 100
          ELSE
            gaussi=-1.d0
          END IF
        END IF
      CONTINUE
c
c  all Gauss points < 0: NCI approach
c
      IF (lambda.NE.0.D0) THEN
        nci=(lambda*mu+1.D0)**(1.D0/lambda)
     &     +0.5D0*(1.D0-lambda)
     &           *(lambda*mu+1.D0)**(1.D0/lambda-2.D0)*sigma**2
      ELSE
        nci=EXP(mu+0.5D0*sigma**2)
      END IF
c
      gaussi=MAX(gaussi,gaustr,nci,0.D0)
c
      RETURN
      END

      SUBROUTINE GaussN(order,points,weights)
      INTEGER order
      DOUBLE PRECISION points,weights
      DIMENSION points(order),weights(order)
c
      DOUBLE PRECISION p1,p2,p3,p4,p5,p6,p7,p8,p9,p10
      DIMENSION p1(1),p2(2),p3(3),p4(4),p5(5),
     $          p6(6),p7(7),p8(8),p9(9),p10(10)
      DOUBLE PRECISION w1,w2,w3,w4,w5,w6,w7,w8,w9,w10
      DIMENSION w1(1),w2(2),w3(3),w4(4),w5(5),
     $          w6(6),w7(7),w8(8),w9(9),w10(10)
c
      DATA p1/0.0d0/
      DATA w1/1.0d0/
c
      DATA p2/-0.70710678118655D0,0.70710678118655D0/
      DATA w2/0.5D0,0.5D0/
c
      DATA p3/-1.2247448713916D0,0.0D0,1.2247448713916D0/
      DATA w3/0.16666666666667D0,0.66666666666667D0,0.16666666666667D0/
c
      DATA p4/-1.6506801238858D0,-0.52464762327529D0,
     $        0.52464762327529D0,1.6506801238858D0/
      DATA w4/0.45875854768069D-1,0.45412414523193D0,
     $        0.45412414523193D0,0.45875854768068D-1/
c
      DATA p5/-2.0201828704561D0,-0.95857246461382D0,0.0D0,
     $        0.95857246461382D0,2.0201828704561D0/
      DATA w5/0.11257411327721D-1,0.22207592200561D0,0.53333333333333D0,
     $        0.22207592200561D0,0.11257411327721D-1/
c
      DATA p6/-2.3506049736745D0,-1.3358490740137D0,
     $        -0.43607741192762D0,0.43607741192762D0,1.3358490740137D0,
     $        2.3506049736745D0/
      DATA w6/0.25557844020562D-2,0.88615746041915D-1,
     $        0.40882846955603D0,0.40882846955603D0,0.88615746041915D-1,
     $        0.25557844020562D-2/
c
      DATA p7/-2.6519613568352D0,-1.6735516287675D0,
     $        -0.81628788285896D0,0.0D0,0.81628788285897D0,
     $        1.6735516287675d0,2.6519613568352D0/
      DATA w7/0.54826885597222D-3,0.30757123967587D-1,
     $        0.24012317860501D0,0.45714285714286D0,0.24012317860501D0,
     $        0.30757123967586D-1,0.54826885597222D-3/
c
      DATA p8/-2.9306374202572D0,-1.9816567566958D0,-1.1571937124468D0,
     $        -0.38118699020732D0,0.38118699020732D0,1.1571937124468D0,
     $         1.9816567566958D0,2.9306374202572D0/
      DATA w8/0.11261453837537D-3,0.9635220120788D-2,0.11723990766176D0,
     $        0.37301225767908D0,0.37301225767908D0,0.11723990766176D0,
     $        0.96352201207883D-2,0.112614538375373D-3/
c
      DATA p9/-3.1909932017815D0,-2.2665805845318D0,-1.4685532892167D0,
     $        -0.72355101875284D0,0.0D0,0.72355101875284D0,
     $         1.4685532892167D0,2.2665805845318D0,3.1909932017815D0/
      DATA w9/2.2345844007746D-05,0.27891413212318D-2,
     $        0.49916406765218D-1,0.24409750289494D0,0.40634920634921D0,
     $        0.24409750289494D0,0.49916406765218D-1,
     $        0.27891413212318D-2,2.2345844007746D-05/
c
      IF (order.EQ.9) THEN
        points=p9
        weights=w9
      ELSE
        IF (order.EQ.8) THEN
          points=p8
          weights=w8
        ELSE
          IF (order.EQ.7) THEN
            points=p7
            weights=w7
          ELSE
            IF (order.EQ.6) THEN
              points=p6
              weights=w6
            ELSE
              IF (order.EQ.5) THEN
                points=p5
                weights=w5
              ELSE
                IF (order.EQ.4) THEN
                  points=p4
                  weights=w4
                ELSE
                  IF (order.EQ.3) THEN
                    points=p3
                    weights=w3
                  ELSE
                    IF (order.EQ.2) THEN
                      points=p2
                      weights=w2
                    ELSE
                      IF (order.EQ.1) THEN
                        points=p1
                        weights=w1
                      END IF
                    END IF
                  END IF
                END IF
              END IF
            END IF
          END IF
        END IF
      END IF
c
      RETURN
      END




      DOUBLE PRECISION FUNCTION invnor(P, Ifault)
      INTEGER Ifault
      DOUBLE PRECISION P
C
C   ALGORITHM AS241  APPL. STATIST. (1988) VOL. 37, NO. 3
C
C   Produces the normal deviate Z corresponding to a given lower
C   tail area of P; Z is accurate to about 1 part in 10**16.
C
C   The hash sums below are the sums of the mantissas of the
C   coefficients.   They are included for use in checking
C   transcription.
C
      DOUBLE PRECISION ZERO, ONE, HALF, 
     *                   SPLIT1, SPLIT2, CONST1,CONST2,
     *               A0, A1, A2, A3, A4, A5, A6, A7,
     *                   B1, B2, B3, B4, B5, B6, B7,
     *               C0, C1, C2, C3, C4, C5, C6, C7,
     *                   D1, D2, D3, D4, D5,D6, D7,
     *                   E0, E1, E2, E3, E4, E5, E6, E7,
     *                   F1, F2, F3, F4, F5, F6, F7,
     *                   Q, R
      PARAMETER (ZERO = 0.D0, ONE = 1.D0, HALF = 0.5D0,
     *      SPLIT1 = 0.425D0, SPLIT2 = 5.D0,
     *      CONST1 = 0.180625D0, CONST2 = 1.6D0)
C
C   Coefficients for P close to 0.5
C
      PARAMETER (A0 = 3.38713 28727 96366 6080D0,
     *         A1 = 1.33141 66789 17843 7745D+2,
     *         A2 = 1.97159 09503 06551 4427D+3,
     *         A3 = 1.37316 93765 50946 1125D+4,
     *         A4 = 4.59219 53931 54987 1457D+4,
     *         A5 = 6.72657 70927 00870 0853D+4,
     *         A6 = 3.34305 75583 58812 8105D+4,
     *         A7 = 2.50908 09287 30122 6727D+3,
     *         B1 = 4.23133 30701 60091 1252D+1,
     *         B2 = 6.87187 00749 20579 0830D+2,
     *         B3 = 5.39419 60214 24751 1077D+3,
     *         B4 = 2.12137 94301 58659 5867D+4,
     *         B5 = 3.93078 95800 09271 0610D+4,
     *         B6 = 2.87290 85735 72194 2674D+4,
     *         B7 = 5.22649 52788 52854 5610D+3)
C   HASH SUM AB    55.88319 28806 14901 4439
C
C   Coefficients for P not close to 0, 0.5 or 1.
C
      PARAMETER (C0 = 1.42343 71107 49683 57734D0,
     *         C1 = 4.63033 78461 56545 29590D0,
     *         C2 = 5.76949 72214 60691 40550D0,
     *         C3 = 3.64784 83247 63204 60504D0,
     *         C4 = 1.27045 82524 52368 38258D0,
     *         C5 = 2.41780 72517 74506 11770D-1,
     *             C6 = 2.27238 44989 26918 45833D-2,
     *         C7 = 7.74545 01427 83414 07640D-4,
     *         D1 = 2.05319 16266 37758 82187D0,
     *         D2 = 1.67638 48301 83803 84940D0,
     *         D3 = 6.89767 33498 51000 04550D-1,
     *         D4 = 1.48103 97642 74800 74590D-1,
     *         D5 = 1.51986 66563 61645 71966D-2,
     *         D6 = 5.47593 80849 95344 94600D-4,
     *         D7 = 1.05075 00716 44416 84324D-9)
C   HASH SUM CD    49.33206 50330 16102 89036
C
C   Coefficients for P near 0 or 1.
C
      PARAMETER (E0 = 6.65790 46435 01103 77720D0,
     *         E1 = 5.46378 49111 64114 36990D0,
     *         E2 = 1.78482 65399 17291 33580D0,
     *         E3 = 2.96560 57182 85048 91230D-1,
     *         E4 = 2.65321 89526 57612 30930D-2,
     *         E5 = 1.24266 09473 88078 43860D-3,
     *         E6 = 2.71155 55687 43487 57815D-5,
     *         E7 = 2.01033 43992 92288 13265D-7,
     *         F1 = 5.99832 20655 58879 37690D-1,
     *         F2 = 1.36929 88092 27358 05310D-1,
     *         F3 = 1.48753 61290 85061 48525D-2,
     *         F4 = 7.86869 13114 56132 59100D-4,
     *         F5 = 1.84631 83175 10054 68180D-5,
     *         F6 = 1.42151 17583 16445 88870D-7,
     *         F7 = 2.04426 31033 89939 78564D-15)
C   HASH SUM EF    47.52583 31754 92896 71629
C
      Ifault = 0
      Q = P - HALF
      IF (ABS(Q) .LE. SPLIT1) THEN
        R = CONST1 - Q * Q
        invnor = Q * (((((((A7 * R + A6) * R + A5) * R + A4) * R + A3)
     *          * R + A2) * R + A1) * R + A0) /
     *            (((((((B7 * R + B6) * R + B5) * R + B4) * R + B3)
     *          * R + B2) * R + B1) * R + ONE)
      RETURN
      ELSE
        IF (Q .LT. ZERO) THEN
          R = P
        ELSE
          R = ONE - P
        END IF
        IF (R .LE. ZERO) THEN
          Ifault = 1
          invnor = ZERO
          RETURN
        END IF
        R = SQRT(-LOG(R))
        IF (R .LE. SPLIT2) THEN
          R = R - CONST2
          invnor = (((((((C7 * R + C6) * R + C5) * R + C4) * R + C3)
     *          * R + C2) * R + C1) * R + C0) /
     *           (((((((D7 * R + D6) * R + D5) * R + D4) * R + D3)
     *          * R + D2) * R + D1) * R + ONE)
        ELSE
          R = R - SPLIT2
          invnor = (((((((E7 * R + E6) * R + E5) * R + E4) * R + E3)
     *          * R + E2) * R + E1) * R + E0) /
     *           (((((((F7 * R + F6) * R + F5) * R + F4) * R + F3)
     *          * R + F2) * R + F1) * R + ONE)
        END IF
        IF (Q .LT. ZERO) invnor = - invnor
        RETURN
      END IF
c
      END

      SUBROUTINE bisect(nu,sigmaB,sigmaW,lambda,norm,absnor,
     $                  abspro,prob)
      DOUBLE PRECISION  nu,sigmaB,sigmaW,lambda,norm,absnor,
     $                  abspro,prob
c
      INTEGER Ifault
      DOUBLE PRECISION prbMIN,prbMAX,prbBIS,
     $                 qMIN,qBIS,qMAX,
     $                 quMIN,quMAX,quBIS,
     $                 invnor,HUGE
      EXTERNAL invnor
      INTRINSIC HUGE

c
c  start bisection algorithm with initial probability interval
      prbMIN=0.05D0
      prbBIS=0.50D0
      prbMAX=0.95D0
c
      qMIN=nu+invnor(prbMIN,Ifault)*sigmaB
      qBIS=nu+invnor(prbBIS,Ifault)*sigmaB
      qMAX=nu+invnor(prbMAX,Ifault)*sigmaB
c
      CALL GaussQ(qMIN,sigmaW,lambda,quMIN)
      CALL GaussQ(qBIS,sigmaW,lambda,quBIS)
      CALL GaussQ(qMAX,sigmaW,lambda,quMAX)

c
c  iterate bisection
 100  IF ((ABS(quMAX-quMIN).GT.absnor).AND.
     c    ((prbMAX-prbMIN).GT.abspro)) THEN
c
c  check intial interval boundaries
        IF (quMIN.GE.norm) THEN
          prbMAX=prbMIN
          quMAX=quMIN
          prbMIN=prbMIN/1.D3
          qMIN=nu+invnor(prbMIN,Ifault)*sigmaB
          CALL GaussQ(qMIN,sigmaW,lambda,quMIN)
        CONTINUE
c
        ELSE
          IF (quMAX.LE.norm) THEN
            prbMIN=prbMAX
            quMIN=quMAX
            prbMAX=1.D0-(1.D0-prbMAX)/1.D3
            qMAX=nu+invnor(prbMAX,Ifault)*sigmaB
            CALL GaussQ(qMAX,sigmaW,lambda,quMAX)
          CONTINUE
c
c
c  perform bisection
          ELSE
            prbBIS=(prbMIN+prbMAX)/2.D0
            qBIS=nu+invnor(prbBIS,Ifault)*sigmaB
            IF (Ifault.EQ.1) print* ,"Ifault = ",Ifault
            CALL GaussQ(qBIS,sigmaW,lambda,quBIS)
c
c  update boundaries
            IF (quBIS.LE.norm) THEN
              prbMIN=prbBIS
              quMIN=quBIS
            ELSE
              prbMAX=prbBIS
              quMAX=quBIS
            END IF
          END IF
        END IF
c
        GOTO 100
      END IF
c
      prob=(prbMIN+prbMAX)/2.D0
c
      RETURN
      END
