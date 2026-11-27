#include <R_ext/RS.h>
#include <stdlib.h> // for NULL
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

/* .C calls */
extern void critFun(const double *pM, const int *pnr, const int *pnc, const int *pnRel,
                    const int *pisTwoMode, const int *pisSym, const int *pdiag,
                    const int *pnColClus, const int *pnRowClus, const int *pnUnitsRowClu,
                    const int *pnUnitsColClu, const int *prowParArr, const int *pcolParArr,
                    const int *papproaches, const int *pmaxBlockTypes,
                    const int *pnBlockTypeByBlock, const int *pblocks, int *pIM, double *pEM,
                    double *pEarr, double *perr, const int *pjustChange,
                    const int *prowCluChange, const int *pcolCluChange, const int *psameIM,
                    const int *pregFun, const int *phomFun, const int *pusePreSpec,
                    const double *ppreSpecM, const double *pcombWeights, const int *pmulReg,
                    const int *pnrInSetByClusters);
extern void optPar(const double *pM, const int *pnr, const int *pnc, const int *pnRel,
                   const int *pisTwoMode, const int *pisSym, const int *pdiag,
                   const int *pjustMove, const int *pnImp, const int *pnColClus,
                   const int *pnRowClus, int *pnUnitsRowClu, int *pnUnitsColClu,
                   int *prowParArr, int *pcolParArr, const int *papproaches,
                   const int *pmaxBlockTypes, const int *pnBlockTypeByBlock,
                   const int *pblocks, int *pIM, double *pEM, double *pEarr, double *perr,
                   const int *pjustChange, int *prowCluChange, int *pcolCluChange,
                   const int *psameIM, const int *pregFun, const int *phomFun,
                   const int *pusePreSpec, const double *ppreSpecM,
                   const int *pminUnitsRowCluster, const int *pminUnitsColCluster,
                   const int *pmaxUnitsRowCluster, const int *pmaxUnitsColCluster,
                   int *psameErr, int *pnIter, const double *pcombWeights,
                   const int *pexchageClusters, const int *pmulReg,
                   const int *pnrInSetByClusters);
extern void optParMulti(const double *pM, const int *pnr, const int *pnc, const int *pnRel,
                        const int *pisTwoMode, const int *pisSym, const int *pdiag,
                        const int *pjustMove, const int *pnColClus, const int *pnRowClus,
                        int *pnUnitsRowClu, int *pnUnitsColClu, int *prowPar, int *pcolPar,
                        int *prowParArr, int *pcolParArr, const int *papproaches,
                        const int *pmaxBlockTypes, const int *pnBlockTypeByBlock,
                        const int *pblocks, int *pIM, double *pEM, double *pEarr, double *perr,
                        const int *pjustChange, int *prowCluChange, int *pcolCluChange,
                        const int *psameIM, const int *pregFun, const int *phomFun,
                        const int *pusePreSpec, const double *ppreSpecM,
                        const int *pminUnitsRowCluster, const int *pminUnitsColCluster,
                        const int *pmaxUnitsRowCluster, const int *pmaxUnitsColCluster,
                        int *psameErr, int *pnIter, const double *pcombWeights,
                        const int *pexchageClusters, const int *pmaxPar,
                        int *pbestColParMatrix, int *pbestRowParMatrix, const int *pmulReg,
                        const int *pnrInSetByClusters);
extern void parArr2Vec(const int *pn, const int *pnClus, const int *pnUnitsClu,
                       const int *pParArr, int *pParVec);
extern void parVec2Arr(const int *pn, int *pnClus, int *pnUnitsClu, int *pParArr,
                       const int *pParVec);

/* .Fortran calls */
extern void F77_NAME(regd)(double *, double *, int *, int *, int *);
extern void F77_NAME(regdne)(double *, double *, int *, int *, int *);
extern void F77_NAME(regdow)(double *, double *, int *, int *, int *);
extern void F77_NAME(regdowne)(double *, double *, int *, int *, int *);
extern void F77_NAME(rege)(double *, double *, int *, int *, int *);
extern void F77_NAME(regene)(double *, double *, int *, int *, int *);
extern void F77_NAME(regenm)(double *, double *, int *, int *, int *);
extern void F77_NAME(regenmdiag)(double *, double *, int *, int *, int *);
extern void F77_NAME(regenmne)(double *, double *, int *, int *, int *);
extern void F77_NAME(regeow)(double *, double *, int *, int *, int *);
extern void F77_NAME(regeowne)(double *, double *, int *, int *, int *);
extern void F77_NAME(regeownm)(double *, double *, int *, int *, int *);
extern void F77_NAME(regeownmdiag)(double *, double *, int *, int *, int *);
extern void F77_NAME(regeownmne)(double *, double *, int *, int *, int *);

static const R_CMethodDef CEntries[] = {
    {"critFun",     (DL_FUNC) &critFun,     32},
    {"optPar",      (DL_FUNC) &optPar,      41},
    {"optParMulti", (DL_FUNC) &optParMulti, 45},
    {"parArr2Vec",  (DL_FUNC) &parArr2Vec,   5},
    {"parVec2Arr",  (DL_FUNC) &parVec2Arr,   5},
    {NULL, NULL, 0}
};

static const R_FortranMethodDef FortranEntries[] = {
    {"regd",         (DL_FUNC) &F77_NAME(regd),         5},
    {"regdne",       (DL_FUNC) &F77_NAME(regdne),       5},
    {"regdow",       (DL_FUNC) &F77_NAME(regdow),       5},
    {"regdowne",     (DL_FUNC) &F77_NAME(regdowne),     5},
    {"rege",         (DL_FUNC) &F77_NAME(rege),         5},
    {"regene",       (DL_FUNC) &F77_NAME(regene),       5},
    {"regenm",       (DL_FUNC) &F77_NAME(regenm),       5},
    {"regenmdiag",   (DL_FUNC) &F77_NAME(regenmdiag),   5},
    {"regenmne",     (DL_FUNC) &F77_NAME(regenmne),     5},
    {"regeow",       (DL_FUNC) &F77_NAME(regeow),       5},
    {"regeowne",     (DL_FUNC) &F77_NAME(regeowne),     5},
    {"regeownm",     (DL_FUNC) &F77_NAME(regeownm),     5},
    {"regeownmdiag", (DL_FUNC) &F77_NAME(regeownmdiag), 5},
    {"regeownmne",   (DL_FUNC) &F77_NAME(regeownmne),   5},
    {NULL, NULL, 0}
};

void attribute_visible R_init_blockmodeling(DllInfo *dll)
{
    R_registerRoutines(dll, CEntries, NULL, FortranEntries, NULL);
    R_useDynamicSymbols(dll, FALSE);
}
