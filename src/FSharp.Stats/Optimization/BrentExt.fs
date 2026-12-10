namespace FSharp.Stats.Optimization

/// <summary>
/// Brent's method for one-dimensional minimization/maximization of a function on a bounded interval.
/// Combines golden section search with parabolic interpolation and needs no derivatives.
/// Finds a local extremum within the given bounds.
/// </summary>
module Brent = 
    open System

    /// (3.9 - sqrt(5)) / 2
    let private goldSectionRatio = 0.831966011250105
    
    /// Machine epsilon (2^-53) used to derive the minimal step size; TO-DO: Refactor to global (ops)
    let private doubleEpsilon = 1.11022302462516E-16

    /// <summary>Computes the next step: a parabolic interpolation step if acceptable, otherwise a golden section step.</summary>
    /// <param name="x">Best point so far.</param>
    /// <param name="v">Previous value of w.</param>
    /// <param name="w">Second best point.</param>
    /// <param name="fx">f(x)</param>
    /// <param name="fv">f(v)</param>
    /// <param name="fw">f(w)</param>
    /// <param name="tolAct">Actual tolerance; minimal step size.</param>
    /// <param name="lowerBound">Current lower bound of the bracket.</param>
    /// <param name="upperBound">Current upper bound of the bracket.</param>
    /// <param name="middleRange">Midpoint of the bracket.</param>
    /// <returns>The step to add to x.</returns>
    let private computeNewStep x v w fx fv fw tolAct lowerBound upperBound middleRange = 

        let newStep = 
            goldSectionRatio * (if x < middleRange then upperBound - x else lowerBound - x)
        let newStep' =
            if (abs (x - w) >= tolAct) then
                let t = (x - w) * (fx - fv)
                let (q,p) = 
                    let q' = (x - v) * (fx - fw)
                    let p' = (x - v) * q' - (x - w) * t
                    let q'' = 2. * (q' - t)
                    if (q'' > 0.) then 
                        q'',-p'
                    else 
                        -q'',p'

                if (abs (p) < abs (newStep * q) && 
                    p > q * (lowerBound - x + 2. * tolAct) && 
                    p < q * (upperBound - x - 2. * tolAct)) then
                    p / q
                else 
                    newStep
            else 
                newStep
        if abs newStep' < tolAct then 
            if newStep' > 0. then tolAct else - tolAct
        else 
            newStep'

    /// <summary>Finds a local minimum of <paramref name="f"/> between the lower and upper bound using Brent's method with the given tolerance. Returns None if the maximum number of iterations is reached.</summary>
    /// <param name="f">Function to optimize.</param>
    /// <param name="lowerBound">Lower end of the search interval (bounds are swapped if reversed).</param>
    /// <param name="upperBound">Upper end of the search interval.</param>
    /// <param name="tolerance">Absolute tolerance on the position of the extremum; must be positive.</param>
    /// <param name="maxIterations">Maximum number of iterations.</param>
    /// <returns>Some x of the extremum, or None if maxIterations was reached.</returns>
    /// <remarks>Raises an exception if a bound or the tolerance is nan/infinite, the tolerance is not positive, or f returns a non-finite value.</remarks>
    /// <example>
    /// <code>
    /// // minimum of (x - 1)^2 in [-5, 5]
    /// Brent.minimize (fun x -> (x - 1.) ** 2.) -5. 5.  // Some 1.0 (approximately)
    /// </code>
    /// </example>
    let minimizeWith f lowerBound upperBound tolerance maxIterations = 
        
        if Double.IsNaN lowerBound || Double.IsInfinity lowerBound then
            failwith "Brent-Method Error: Value lowerBound is either nan or infinite"

        if Double.IsNaN upperBound || Double.IsInfinity upperBound then
            failwith "Brent-Method Error: Value upperBound is either nan or infinite"

        if Double.IsNaN tolerance || Double.IsInfinity tolerance then
            failwith "Brent-Method Error: Value tolerance is either nan or infinite"

        if tolerance <= 0. then
            failwith "Brent-Method Error: Tolerance can't be smaller than or equal to zero"

        let (lowerBound,upperBound) = 
            if lowerBound > upperBound then upperBound,lowerBound else lowerBound,upperBound
        
        let v = lowerBound + goldSectionRatio * (upperBound - lowerBound)
        let fv = f v

        let sqrtEps = sqrt(doubleEpsilon)

        let rec mainLoop i x v w fx fv fw lowerBound upperBound =
            if i = maxIterations then 
                None
            else 
                let range = upperBound - lowerBound
                let middleRange = (lowerBound + upperBound) / 2.0
                let tolAct = sqrtEps * abs(x) + tolerance / 3.
                if (abs (x - middleRange) + range / 2. <= 2. * tolAct) then
                    Some x  
                else

                    let newStep =  computeNewStep x v w fx fv fw tolAct lowerBound upperBound middleRange           

                    let t = x + newStep
                    let ft = f t

                    if (Double.IsNaN ft || Double.IsInfinity ft) then
                        failwith "Brent-Method Error: function is not finite"

                    if ft <= fx then                
                        let (lowerBound',upperBound') =
                            if t < x then                         
                                lowerBound,x
                            else                         
                                x, upperBound  
                        mainLoop (i+1) t w x ft fw fx lowerBound' upperBound'

                    else                
                        let (lowerBound',upperBound') =
                            if t < x then 
                                t,upperBound
                            else 
                                lowerBound,t
                        if (ft <= fw || w = x) then
                            mainLoop (i+1) x w t fx fw ft lowerBound' upperBound'
                        elif (ft <= fv || v = x || v = w) then 
                            mainLoop (i+1) x t w fx ft fw lowerBound' upperBound'
                        else
                            mainLoop (i+1) x v w fx fv fw lowerBound' upperBound'
        //Initialize loop
        mainLoop 0 v v v fv fv fv lowerBound upperBound

    /// <summary>Finds a local minimum of <paramref name="f"/> between the lower and upper bound using Brent's method with tolerance 1e-7 and at most 100 iterations. Returns None if 100 iterations are reached.</summary>
    /// <param name="f">Function to optimize.</param>
    /// <param name="lowerBound">Lower end of the search interval (bounds are swapped if reversed).</param>
    /// <param name="upperBound">Upper end of the search interval.</param>
    /// <returns>Some x of the extremum, or None if 100 iterations were reached.</returns>
    /// <remarks>Raises an exception if a bound or the tolerance is nan/infinite, the tolerance is not positive, or f returns a non-finite value.</remarks>
    /// <example>
    /// <code>
    /// // minimum of (x - 1)^2 in [-5, 5]
    /// Brent.minimize (fun x -> (x - 1.) ** 2.) -5. 5.  // Some 1.0 (approximately)
    /// </code>
    /// </example>
    let minimize f lowerBound upperBound = 
        minimizeWith f lowerBound upperBound 1.0E-7 100

    /// <summary>Finds a local maximum of <paramref name="f"/> between the lower and upper bound using Brent's method with the given tolerance. Returns None if the maximum number of iterations is reached.</summary>
    /// <param name="f">Function to optimize.</param>
    /// <param name="lowerBound">Lower end of the search interval (bounds are swapped if reversed).</param>
    /// <param name="upperBound">Upper end of the search interval.</param>
    /// <param name="tolerance">Absolute tolerance on the position of the extremum; must be positive.</param>
    /// <param name="maxIterations">Maximum number of iterations.</param>
    /// <returns>Some x of the extremum, or None if maxIterations was reached.</returns>
    /// <remarks>Raises an exception if a bound or the tolerance is nan/infinite, the tolerance is not positive, or f returns a non-finite value.</remarks>
    /// <example>
    /// <code>
    /// // maximum of (x - 1)^2 in [-5, 5]
    /// Brent.maximize (fun x -> -(x - 1.) ** 2.) -5. 5.  // Some 1.0 (approximately)
    /// </code>
    /// </example>
    let maximizeWith f lowerBound upperBound tolerance maxIterations =
        let f' = fun x -> - f x
        minimizeWith f' lowerBound upperBound tolerance maxIterations

    /// <summary>Finds a local maximum of <paramref name="f"/> between the lower and upper bound using Brent's method with tolerance 1e-7 and at most 100 iterations. Returns None if 100 iterations are reached.</summary>
    /// <param name="f">Function to optimize.</param>
    /// <param name="lowerBound">Lower end of the search interval (bounds are swapped if reversed).</param>
    /// <param name="upperBound">Upper end of the search interval.</param>
    /// <returns>Some x of the extremum, or None if 100 iterations were reached.</returns>
    /// <remarks>Raises an exception if a bound or the tolerance is nan/infinite, the tolerance is not positive, or f returns a non-finite value.</remarks>
    /// <example>
    /// <code>
    /// // maximum of (x - 1)^2 in [-5, 5]
    /// Brent.maximize (fun x -> -(x - 1.) ** 2.) -5. 5.  // Some 1.0 (approximately)
    /// </code>
    /// </example>
    let maximize f lowerBound upperBound =
        let f' = fun x -> - f x
        minimizeWith f' lowerBound upperBound 1.0E-7 100