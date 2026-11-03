*! partialhdfejl 1.1.10 3 November 2026

cap program drop partialhdfejl
program define partialhdfejl
  version 15
  cap jl GetEnv, quietly
  local env `r(env)'
  reghdfejl_load
  cap noi _partialhdfejl `0'
  local rc = _rc
  jl SetEnv `env', quietly
  forvalues i=1/0$reghdfejl_stringvar_ct {
    cap drop reghdfejl_stringvar_`i'
  }
  macro drop reghdfejl_stringvar_ct
  exit `rc'
end

cap program drop _partialhdfejl
program define _partialhdfejl
  version 15

  syntax varlist [if] [in] [aw pw fw iw/], Absorb(string) [GENerate(string) PREfix(string) replace ITerations(integer 16000) gpu TOLerance(real 1e-8) compact by(varlist)]

  _assert `iterations'>0, msg("{cmdab:It:erations()} must be positive.") rc(198)
  _assert `tolerance'>0, msg("{cmdab:tol:erance()} must be positive.") rc(198)

  if (`"`generate'"'!="") + (`"`prefix'"'!="") != 1 {
    di as err "Specify exactly one of {cmdab:gen:erate()} or {cmdab:pre:fix()}."
    exit 198
  }
  
  marksample touse
  markout `touse' `by'

  local gpulib = cond(c(os)=="MacOSX", "Metal", "CUDA")
  if "`gpu'"!="" local methodopt , method = :`gpulib'

  if strpos("`varlist'", ".") | strpos("`varlist'", "#") | strpos("`varlist'", "-") | strpos("`varlist'", "?") | strpos("`varlist'", "*") | strpos("`varlist'", "~") {
    fvexpand `varlist' if `touse'
    local varlist
    foreach var in `r(varlist)' {
      _ms_parse_parts `var'
      if !r(omit) local varlist `varlist' `var'
    }
    fvrevar `varlist' if `touse'
    local varlist `r(varlist)'
  }

  if `"`generate'"'!="" _assert `:word count `generate''==`:word count `varlist'', msg("generate() option has wrong number of variable names") rc(198)

  if `"`exp'"' != "" {
    cap confirm var `exp'
    if _rc {
      tempname wtvar
      gen double `wtvar' = `exp' if `touse'
    }
    else local wtvar `exp'
    local wtopt , weights = :`wtvar'
  }
  
  local _varlist: copy local varlist
  local Ndepvars: word count `varlist'
  local 0: copy local absorb
  syntax anything(equalok)
  reghdfejl_parse_absorb `anything' if `touse'
  local feterms `r(feterms)'
  local absorbvars `r(absorbvars)'
  markout `touse' `absorbvars'

  if "`by'"!="" {
    tempvar id
    egen `id' = group(`by')
  }

  if "`compact'"!="" {
    tempfile compactfile
    save "`compactfile'"
    keep `_varlist' `absorbvars' `wtvar' `touse'
    qui keep if `touse'
  }

  local vars `_varlist' `absorbvars' `wtvar'
  local vars: list uniq vars

  jl PutVarsToDF `vars' `id' if `touse', nomissing double
  qui _jl: size(df,1)
  _assert `r(ans)', rc(2001) msg(insufficient observations)
  if "`compact'" !="" drop _all

  if "`id'"=="" _jl: p = partial_out(df, @formula(`:subinstr local _varlist " " " + ", all' ~ 1 `feterms') `wtopt', tol=`tolerance', maxiter=`iterations' `methodopt')[1];
  else {
    _jl: for i in 1:Int(maximum(df.`id')) ///
           v = findall(x->x==i, df.`id'); ///
           if length(v)>0 ///
             p = partial_out(view(df,v,:), @formula(`:subinstr local _varlist " " " + ", all' ~ 1 `feterms') `wtopt', tol=`tolerance', maxiter=`iterations' `methodopt')[1]; ///
             for j in 1:`Ndepvars' ///
               _p,_df = p[!,j],df[!,j]; ///
               for k in eachindex(v) ///
                 _df[v[k]] = _p[k] ///
               end ///
             end ///
           end ///
         end; ///
         p = df;
  }

  if "`compact'"!="" {
    _jl: GC.gc();
    use `compactfile'
  }

  if `"`prefix'"' != "" local generate `prefix'`: subinstr local _varlist " " " `prefix'", all'
    else if "`replace'"!="" {
      tempname t
      _jl: SF_scal_save("`t'", size(df)[1]);
      if `t' < _N {
        foreach var in `generate' {
          cap replace `var' = .
        }
      }
    }

  jl GetVarsFromDF `generate' if `touse', source(p) cols(`_varlist') `replace'

  foreach var in `generate' {
    label var `var' "Residuals"
  }

  _jl: v = df = p = nothing;
end
