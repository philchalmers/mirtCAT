#include "item_functions.h"
// The majority of these functions are modification of code from the 
// mirt package, version 1.7.1. December 22, 2014

RcppExport SEXP ComputeCriteria(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
RcppExport SEXP ComputeCriteriaMats(SEXP, SEXP, SEXP, SEXP);
RcppExport SEXP ItemInfo(SEXP, SEXP);

static const R_CallMethodDef CallEntries[] = {
    {"ComputeCriteria", (DL_FUNC) &ComputeCriteria, 6},
    {"ComputeCriteriaMats", (DL_FUNC) &ComputeCriteriaMats, 4},
    {"ItemInfo", (DL_FUNC) &ItemInfo, 2},
    {NULL, NULL, 0}
};

RcppExport void R_init_mirtCAT(DllInfo* info) {
    R_registerRoutines(info, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(info, FALSE);
    R_forceSymbols(info, TRUE);
}

double antilogit(const double *x)
{
    double ret;
    if(*x > 998.0) ret = 1.0;
    else if(*x < -998.0) ret = 0.0;
    else ret = 1.0 / (1.0 + exp(-1.0 * (*x)));
    return(ret);
}

double vecsum(const vector<double> &x)
{
    double sum = 0.0;
    const int size = x.size();
    for(int i = 0; i < size; ++i)
        sum += x[i];
    return(sum);
}

SEXP vec2mat(vector<double> &x, const int &nrow, const int &ncol) 
{
  NumericVector output = wrap(x);
  output.attr("dim") = Dimension(nrow, ncol);
  return(output);
}

void itemTrace(double &P, double &Pstar, const vector<double> &a, const double *d,
        const vector<double> &Theta, const int &nfact, const double *g, const double *u)
{
    if((*u - *g) > 0){
        double z = *d;
        for (int j = 0; j < nfact; ++j)
            z += a[j] * Theta[j];
        if(z > ABS_MAX_Z) z = ABS_MAX_Z;
        else if(z < -ABS_MAX_Z) z = -ABS_MAX_Z;
        Pstar = 1.0 / (1.0 + exp(-z));
        P = *g + (*u - *g) * Pstar;
    }
}

void P_graded(vector<double> &P, const vector<double> &par,
    const vector<double> &Theta, const int &nfact, const int &nint)
{
    vector<double> a(nfact), d(nint);
    for(int i = 0; i < nfact; ++i) a[i] = par[i];
    for(int i = 0; i < nint; ++i) d[i] = par[i + nfact];
    const double nullzero = 0.0, nullone = 1.0;
    vector<double> Pk(nint + 2);
    const int Pk_size = Pk.size();
    Pk[0] = 1.0;
    for(int i = 0; i < nint; ++i){
        double tmp1, tmp2;
        itemTrace(tmp1, tmp2, a, &d[i], Theta, nfact, &nullzero, &nullone);
        Pk[i+1] = tmp2;
    }
    int which = nint;
    for(int i = (Pk_size-2); i >= 0; --i){
        P[which] = Pk[i] - Pk[i+1];
        if(P[which] < 1e-50) P[which] = 1e-50;
        else if((1.0 - P[which]) < 1e-50) P[which] = 1.0 - 1e-50;
        --which;
    }
}

// divide-by-total probabilities given the linear predictors
void P_softmax(vector<double> &P, vector<double> z)
{
    const int ncat = z.size();
    const double maxz = *std::max_element(z.begin(), z.end());
    double Den = 0.0;
    for(int j = 0; j < ncat; ++j){
        z[j] -= maxz;
        if(z[j] < -ABS_MAX_Z) z[j] = -ABS_MAX_Z;
        P[j] = exp(z[j]);
        Den += P[j];
    }
    for(int j = 0; j < ncat; ++j) P[j] /= Den;
}

void I_dich(arma::mat &info_mat, const S4 &item, 
	const vector<double> &par, const vector<double> &Theta, const int &nfact)
{
	vector<double> a(nfact);
    for(int i = 0; i < nfact; ++i) a[i] = par[i];
    const int len = par.size();
    const double utmp = par[len-1];
    const double gtmp = par[len-2];
    const double d = par[len-3];
    const double g = antilogit(&gtmp);
    const double u = antilogit(&utmp);
    double P = 0, Ps = 0;
    itemTrace(P, Ps, a, &d, Theta, nfact, &g, &u);
    double Q = 1.0 - P;
    double PQ = (1.0 - Ps) * Ps;
    for(int i = 0; i < nfact; ++i){
        double dP1 = (u-g) * a[i] * PQ;
        for(int j = 0; j < nfact; ++j){
            if(i < j){
                double dP2 = (u-g) * a[j] * PQ;
                info_mat(i,j) = dP1 * dP2 / Q + dP1 * dP2 / P;
                info_mat(j,i) = info_mat(i,j);
            } else {
                info_mat(i,i) = dP1 * dP1 / Q + dP1 * dP1 / P;
            }
        }
    }
    
}

void I_graded(arma::mat &info_mat, const S4 &item, 
	const vector<double> &par, const vector<double> &Theta, const int &nfact)
{
    const int ncat = as<int>(item.slot("ncat"));
    vector<double> P(ncat);
    P_graded(P, par, Theta, nfact, ncat-1);
    vector<double> Pstar(ncat+1);
    double accum = 0.0;
    for(int c = ncat-1; c >= 0; --c){
        accum += P[c];
        Pstar[c] = accum;
    }
    
    for(int i = 0; i < nfact; ++i){
        for(int j = i; j < nfact; ++j){
            double info = 0.0;
            for(int c = ncat-1; c >= 0; --c){
                double dP = (Pstar[c]*(1 - Pstar[c]) - Pstar[c+1]*(1 - Pstar[c+1]));
                info += par[i] * par[j] * dP * dP / P[c];
           }
           if(i <= j)
               info_mat(i,j) = info;
           if(i != j)
              info_mat(j,i) = info_mat(i,j);
        }      
    }
}

void I_nominal(arma::mat &info_mat, const S4 &item, 
	const vector<double> &par, const vector<double> &Theta, const int &nfact,
	const bool &has_mat)
{
    // linear predictors are z_c = sum_j a_j * ak_cj * theta_j + d_c. The scoring values ak_cj 
    // are the same for every trait unless a scoring matrix (gpcm_mats) was supplied
    const int ncat = as<int>(item.slot("ncat"));
    const int dloc = nfact + ncat * (has_mat ? nfact : 1);
    arma::mat slopes(ncat, nfact);
    vector<double> z(ncat), P(ncat);
    for(int c = 0; c < ncat; ++c){
        z[c] = par[dloc + c];
        for(int j = 0; j < nfact; ++j){
            slopes(c,j) = par[j] * par[nfact + c + (has_mat ? j*ncat : 0)];
            z[c] += slopes(c,j) * Theta[j];
        }
    }
    P_softmax(P, z);
    // information is the covariance matrix of the category slopes
    vector<double> mean(nfact, 0.0);
    for(int j = 0; j < nfact; ++j)
        for(int c = 0; c < ncat; ++c)
            mean[j] += P[c] * slopes(c,j);
    for(int i = 0; i < nfact; ++i)
        for(int j = 0; j < nfact; ++j)
            for(int c = 0; c < ncat; ++c)
                info_mat(i,j) += P[c] * (slopes(c,i) - mean[i]) * (slopes(c,j) - mean[j]);
}

void I_comp(arma::mat &info_mat, const S4 &item, 
	const vector<double> &par, const vector<double> &Theta, const int &nfact)
{
    // P = g + (u - g) * prod_j P_j, where P_j = 1 / (1 + exp(-(a_j * theta_j + d_j))).
    // Traits that the item does not load on (cpow = 0) are not part of the product
    const vector<int> cpow = as< vector<int> >(item.slot("cpow"));
    const double gtmp = par[nfact*2];
    const double utmp = par[nfact*2 + 1];
    const double g = antilogit(&gtmp);
    const double u = antilogit(&utmp);
    vector<double> dlog(nfact);
    double Pstar = 1.0;
    for(int j = 0; j < nfact; ++j){
        if(cpow[j] == 0) continue;
        double z = par[j] * Theta[j] + par[j+nfact];
        if(z > ABS_MAX_Z) z = ABS_MAX_Z;
        else if(z < -ABS_MAX_Z) z = -ABS_MAX_Z;
        const double Pj = 1.0 / (1.0 + exp(-z));
        Pstar *= Pj;
        dlog[j] = par[j] * (1.0 - Pj);
    }
    const double P = g + (u - g) * Pstar;
    const double PQ = P * (1.0 - P);
    if(PQ <= 0.0) return;
    const double con = (u - g) * Pstar;
    for(int i = 0; i < nfact; ++i)
        for(int j = 0; j < nfact; ++j)
            info_mat(i,j) = con * dlog[i] * con * dlog[j] / PQ;
}

void I_nested(arma::mat &info_mat, const S4 &item, 
	const vector<double> &par, const vector<double> &Theta, const int &nfact)
{
    // P(correct) = Pd and P(distractor k) = (1 - Pd) * Pn_k, where Pd is the dichotomous
    // model and Pn_k the nominal model for the distractors (unit slopes on each trait)
    const int ndist = as<int>(item.slot("ncat")) - 1;
    vector<double> a(nfact), ak(ndist), z(ndist);
    double theta_sum = 0.0;
    for(int i = 0; i < nfact; ++i){
        a[i] = par[i];
        theta_sum += Theta[i];
    }
    for(int k = 0; k < ndist; ++k){
        ak[k] = par[nfact + 3 + k];
        z[k] = ak[k] * theta_sum + par[nfact + 3 + ndist + k];
    }
    const double d = par[nfact];
    const double g = antilogit(&par[nfact+1]);
    const double u = antilogit(&par[nfact+2]);
    double P = 0.0, Ps = 0.0;
    itemTrace(P, Ps, a, &d, Theta, nfact, &g, &u);
    const double Q = 1.0 - P;
    if(P <= 0.0 || Q <= 0.0) return;
    const double con = (u - g) * Ps * (1.0 - Ps);
    vector<double> Pn(ndist);
    P_softmax(Pn, z);
    double mean_ak = 0.0;
    for(int k = 0; k < ndist; ++k) mean_ak += ak[k] * Pn[k];
    for(int i = 0; i < nfact; ++i){
        for(int j = 0; j < nfact; ++j){
            const double dPi = con * a[i], dPj = con * a[j];
            double info = dPi * dPj / P;
            for(int k = 0; k < ndist; ++k){
                if(Pn[k] <= 0.0) continue;
                const double dn = Q * (ak[k] - mean_ak);
                info += Pn[k] * (dn - dPi) * (dn - dPj) / Q;
            }
            info_mat(i,j) = info;
        }
    }
}

// information from mirt for the classes without a compiled version above
void I_mirt(arma::mat &info_mat, const S4 &item, const vector<double> &Theta)
{
    const int nfact = Theta.size();
    Function iteminfo = Environment::namespace_env("mirt")["iteminfo"];
    NumericMatrix theta(1, nfact);
    for(int i = 0; i < nfact; ++i) theta(0,i) = Theta[i];
    info_mat = as<arma::mat>(iteminfo(_["x"] = item, _["Theta"] = theta, 
                                      _["multidim_matrix"] = true));
    // 0/0 when a category probability underflows, which only happens far from the item 
    // location, where there is no information
    if(!info_mat.is_finite()) info_mat.zeros();
}

arma::mat Info(const S4 &item, const vector<double> &Theta){
    const int nfact = Theta.size();
    arma::mat info_mat = arma::zeros<arma::mat>(nfact, nfact); 
    const vector<double> par = as< vector<double> >(item.slot("par"));
    // the class name is used because mirt reuses the integer itemclass codes
    const std::string cls = as<std::string>(item.attr("class"));

    if(cls == "dich")
        I_dich(info_mat, item, par, Theta, nfact);
    else if(cls == "graded")
        I_graded(info_mat, item, par, Theta, nfact);
    else if(cls == "gpcm" || cls == "nominal")
        I_nominal(info_mat, item, par, Theta, nfact, as<bool>(item.slot("mat")));
    else if(cls == "partcomp")
        I_comp(info_mat, item, par, Theta, nfact);
    else if(cls == "nestlogit")
        I_nested(info_mat, item, par, Theta, nfact);
    else 
        I_mirt(info_mat, item, Theta);
    return(info_mat);
}

RcppExport SEXP ItemInfo(SEXP Ritem, SEXP RTheta){
    BEGIN_RCPP

    const S4 item(Ritem);
    const vector<double> Theta = as< vector<double> >(RTheta);
    arma::mat ret = Info(item, Theta);
    return(wrap(ret));
    END_RCPP
}
