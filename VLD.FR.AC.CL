*-----------------------------------------------------------------------------
* <Rating>10</Rating>
*-----------------------------------------------------------------------------
*-----------------------------------------------------------------------------
* <RATING>18</RATING>
*-----------------------------------------------------------------------------
****************************************************************************************************************
*OBJECTIVE: THIS SUBROUTINE VALIDATE SOME CUSTOMER  FIELDS BEFOR ACCOUNT CLOSE                         *
*DEVELOPER: DEBASHIS KUMAR DEY                                                                                   *
*RELEASE DATE: 2025-05-22                                                                                     *
****************************************************************************************************************
    SUBROUTINE VLD.FR.AC.CL
!  PROGRAM VLD.FR.AC.CL
    $INSERT GLOBUS.BP I_COMMON
    $INSERT GLOBUS.BP I_EQUATE
    $INSERT GLOBUS.BP I_F.ACCOUNT
    $INSERT GLOBUS.BP I_F.CUSTOMER
    $INSERT GLOBUS.BP I_F.ACCOUNT.CLOSURE
    $INSERT GLOBUS.BP I_F.ACCOUNT.CLASS

    GOSUB INIT
    GOSUB OPENFILES
    GOSUB PROCESS
    RETURN

*--------
INIT:
*--------

    FN.AC = 'FBNK.ACCOUNT';                 F.AC = ''
    FN.AC.CL = 'FBNK.ACCOUNT.CLOSURE';      F.AC.CL = ''
    FN.CU='FBNK.CUSTOMER' ;                 F.CU=''
    FN.CL='F.ACCOUNT.CLASS';                F.CL=''

    Y.CU.LRT = 'FATHER.NAME' :@VM : 'MOTHER.NAME' : @VM : 'PRE.DIVISION' : @VM : 'PRE.DISTRICT' : @VM
    Y.CU.LRT := 'PRE.UPAZILA' :@VM: 'ISSUE.COUNTRY' :@VM: 'CUS.FIN'

    Y.CUS.ID = ''

    Y.CU.LRT.POS = ''
    CALL MULTI.GET.LOC.REF('CUSTOMER', Y.CU.LRT, Y.CU.LRT.POS)

    CALL F.READ(FN.CL, "U-CD", R.CD.CLS, F.CL, CD.ERR)
    CALL F.READ(FN.CL, "U-STD", R.STD.CLS, F.CL, STD.ERR)
    CALL F.READ(FN.CL, "U-TERM", R.TERM.CLS, F.CL, TERM.ERR)
    CALL F.READ(FN.CL, "U-DEMAND", R.DEMAND.CLS, F.CL, DEMAND.ERR)
    CALL F.READ(FN.CL, "U-CCH", R.CCH.CLS, F.CL, CCH.ERR)
    CALL F.READ(FN.CL, "U-CCP", R.CCP.CLS, F.CL, CCP.ERR)
    CALL F.READ(FN.CL, "U-STAFF", R.STAFF.CLS, F.CL, STAFF.ERR)


    Y.CATS = R.CD.CLS<AC.CLS.CATEGORY> : @VM : R.STD.CLS<AC.CLS.CATEGORY> : @VM : R.TERM.CLS<AC.CLS.CATEGORY> : @VM
    Y.CATS := R.DEMAND.CLS<AC.CLS.CATEGORY> : @VM : R.CCH.CLS<AC.CLS.CATEGORY> : @VM : R.CCP.CLS<AC.CLS.CATEGORY> : @VM
    Y.CATS := R.STAFF.CLS<AC.CLS.CATEGORY>: @VM :'6003':@VM: '6051'

    RETURN

*----------
OPENFILES:
*----------
    CALL OPF(FN.AC,F.AC)
    CALL OPF(FN.AC.CL,F.AC.CL)
    CALL OPF(FN.CU,F.CU)
    CALL OPF(FN.CL,F.CL)
    CALL GET.LOC.REF('ACCOUNT','AUTH.SIGN.ID',F.SI.POS)

    RETURN

*----------
PROCESS:
*----------
    IF V$FUNCTION EQ "I" THEN

        CALL F.READ(FN.AC, ID.NEW, R.AC, F.AC, ERR)
!DEBUG
        Y.CUS.ID = R.AC<AC.CUSTOMER>
        Y.CATEGORY = R.AC<AC.CATEGORY>
        CALL F.READ(FN.CU, Y.CUS.ID , R.CU, F.CU, ERR)

        IF R.CU<EB.CUS.CUSTOMER.STATUS> EQ 1 THEN
            GOSUB CUS.FLD.CHECK
        END
        ELSE

            FINDSTR Y.CATEGORY IN Y.CATS SETTING AP,VP THEN
                Y.AUTH.ID = R.AC<AC.LOCAL.REF, F.SI.POS>
                Y.REL.CUS = R.CU<EB.CUS.REL.CUSTOMER>
                Y.EXP4 = NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,3>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,4>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,5>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,6>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,7>>)
                Y.EXP5 = NOT(R.CU<EB.CUS.SMS.1>) OR NOT(R.CU<EB.CUS.RELATION.CODE>) OR NOT(R.CU<EB.CUS.REL.CUSTOMER>) OR NOT(R.CU<EB.CUS.ROLE>)

                IF Y.EXP4 OR Y.EXP5 THEN
                    V.NO = DCOUNT(R.NEW(AC.ACL.OVERRIDE), VM) + 1
                    TEXT ="PLEASE ENTER THE MANDATORY FIELD IN CUSTOMER#" : Y.CUS.ID
                    CALL STORE.OVERRIDE(V.NO)
!ETEXT ="PLEASE ENTER THE MANDATORY FIELD IN CUSTOMER# " : Y.CUS.ID
!CALL STORE.END.ERROR

                    RETURN
                END
                ELSE
                    Y.REL.CNT = DCOUNT(Y.REL.CUS, @VM)
                    FOR I = 1 TO Y.REL.CNT
                        Y.CUS.ID = Y.REL.CUS<I>
                        CALL F.READ(FN.CU, Y.CUS.ID , R.CU, F.CU, ERR)
                        GOSUB CUS.FLD.CHECK
                    NEXT I
                END
            END
        END
    END

    RETURN

*-------------
CUS.FLD.CHECK:
*-------------
!DEBUG
    Y.EXP1 = NOT(R.CU<EB.CUS.GENDER>) OR NOT(R.CU<EB.CUS.NATIONALITY>) OR NOT(R.CU<EB.CUS.SMS.1>) OR NOT(R.CU<EB.CUS.COUNTRY>) OR NOT(R.CU<EB.CUS.POST.CODE>)
    Y.EXP2= NOT(R.CU<EB.CUS.LEGAL.DOC.NAME>) OR NOT(R.CU<EB.CUS.LEGAL.ID>) OR NOT(R.CU<EB.CUS.LEGAL.ISS.DATE>) OR NOT(R.CU<EB.CUS.DATE.OF.BIRTH>)
    Y.EXP3 = NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,1>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,2>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,3>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,4>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,5>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,6>>) OR NOT(R.CU<EB.CUS.LOCAL.REF,Y.CU.LRT.POS<1,7>>)

    IF Y.EXP1 OR Y.EXP2 OR Y.EXP3 THEN
        V.NO = DCOUNT(R.NEW(AC.ACL.OVERRIDE), VM) + 1
        TEXT ="PLEASE ENTER THE MANDATORY FIELD IN CUSTOMER#" : Y.CUS.ID
        CALL STORE.OVERRIDE(V.NO)
!ETEXT ="PLEASE ENTER THE MANDATORY FIELD IN CUSTOMER#" : Y.CUS.ID
!CALL STORE.END.ERROR
        RETURN
    END
