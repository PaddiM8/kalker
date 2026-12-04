use crate::{as_number_or_return, errors::KalkError, float, kalk_value::KalkValue, primitive};

// B_2, B_4, ..., B_24, stored as exact numerator/denominator pairs.
const BERNOULLI: [(f64, f64); 12] = [
    (1.0, 6.0),
    (-1.0, 30.0),
    (1.0, 42.0),
    (-1.0, 30.0),
    (5.0, 66.0),
    (-691.0, 2730.0),
    (7.0, 6.0),
    (-3617.0, 510.0),
    (43867.0, 798.0),
    (-174611.0, 330.0),
    (854513.0, 138.0),
    (-236364091.0, 2730.0),
];

pub fn zeta(x: KalkValue) -> Result<KalkValue, KalkError> {
    let (real, imaginary, unit) = as_number_or_return!(x);
    if unit.is_some() {
        return Err(KalkError::InvalidUnit);
    }
    if !real.is_finite() || !imaginary.is_finite() {
        return Err(KalkError::Expected("a finite number".into()));
    }
    if real == 1.0 && imaginary == 0.0 {
        return Err(KalkError::EvaluationError("zeta has a pole at 1".into()));
    }

    #[cfg(feature = "rug")]
    if imaginary == 0.0 {
        return Ok(KalkValue::Number(real.zeta(), float!(0), None));
    }

    let re = primitive!(real);
    let im = primitive!(imaginary);
    // Exact trivial zeros also work beyond the approximation's range.
    if imaginary == 0.0 && re < 0.0 && re % 2.0 == 0.0 {
        return Ok(KalkValue::from(0.0));
    }

    // Keep cancellation and work bounded for the Euler–Maclaurin path.
    if real < -4.0 || imaginary.clone().abs() > 128.0 {
        return Err(KalkError::EvaluationError(
            "zeta approximation requires Re(s) >= -4 and |Im(s)| <= 128".into(),
        ));
    }
    if real > 128.0 {
        // The tail is smaller than 2^-127 here.
        return Ok(KalkValue::from(1.0));
    }

    // Euler–Maclaurin continuation (NIST DLMF 25.2.9).
    // Start the tail at N, not at N+1, so that its endpoint term is +N^-s/2.
    let n = 24 + im.abs().ceil() as u32;
    let n_float = f64::from(n);
    let minus_s = KalkValue::Number(-real.clone(), -imaginary.clone(), None);
    let offset = real.clone() - 1.0f64;
    let mut scale = offset.clone().abs();
    if imaginary.clone().abs() > scale {
        scale = imaginary.clone().abs();
    }
    let normalized_pole = KalkValue::Number(
        offset / scale.clone(),
        imaginary.clone() / scale.clone(),
        None,
    );
    let s = KalkValue::Number(real, imaginary, None);
    let mut sum = KalkValue::from(0.0);
    for k in 1..n {
        let term = KalkValue::from(f64::from(k)).pow_without_unit(&minus_s)?;
        sum = sum.add_without_unit(&term)?;
    }

    let tail = KalkValue::from(n_float).pow_without_unit(&minus_s)?;
    // Divide by the normalized offset first to avoid squaring a tiny |s-1|.
    let (integral_re, integral_im) = tail
        .clone()
        .mul_without_unit(&KalkValue::from(n_float))?
        .div_without_unit(&normalized_pole)?
        .values();
    let integral = KalkValue::Number(integral_re / scale.clone(), integral_im / scale, None);
    let endpoint = tail.clone().mul_without_unit(&KalkValue::from(0.5))?;
    sum = sum
        .add_without_unit(&integral)?
        .add_without_unit(&endpoint)?;

    // scaled_rising = (s)_(2k-1) / ((2k)! N^(2k-1)).
    let mut scaled_rising = s
        .clone()
        .div_without_unit(&KalkValue::from(2.0 * n_float))?;
    for (index, &(numerator, denominator)) in BERNOULLI.iter().enumerate() {
        let bernoulli =
            KalkValue::from(numerator).div_without_unit(&KalkValue::from(denominator))?;
        let correction = tail
            .clone()
            .mul_without_unit(&scaled_rising)?
            .mul_without_unit(&bernoulli)?;
        sum = sum.add_without_unit(&correction)?;

        if index + 1 < BERNOULLI.len() {
            let k2 = 2.0 * (index + 1) as f64;
            let a = s.clone().add_without_unit(&KalkValue::from(k2 - 1.0))?;
            let b = s.clone().add_without_unit(&KalkValue::from(k2))?;
            let divisor = KalkValue::from(n_float * n_float * (k2 + 1.0) * (k2 + 2.0));
            scaled_rising = scaled_rising
                .mul_without_unit(&a)?
                .mul_without_unit(&b)?
                .div_without_unit(&divisor)?;
        }
    }

    Ok(sum)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn known_zeta_values() {
        let cases = [
            (2.0, 0.0, std::f64::consts::PI.powi(2) / 6.0, 0.0),
            (0.0, 0.0, -0.5, 0.0),
            (-1.0, 0.0, -1.0 / 12.0, 0.0),
            (-2.0, 0.0, 0.0, 0.0),
            (0.5, 14.0, 0.02224114260999359, -0.1032581232664501),
            (0.5, -14.0, 0.02224114260999359, 0.1032581232664501),
        ];
        for (re, im, expected_re, expected_im) in cases {
            let result = zeta(KalkValue::Number(float!(re), float!(im), None)).unwrap();
            assert!((result.to_f64() - expected_re).abs() < 1e-10);
            assert!((result.imaginary_to_f64() - expected_im).abs() < 1e-10);
        }
    }

    #[test]
    fn zeta_reports_its_pole() {
        assert!(matches!(
            zeta(KalkValue::from(1.0)),
            Err(KalkError::EvaluationError(_))
        ));
    }

    #[test]
    fn zeta_close_to_pole_does_not_square_a_tiny_denominator() {
        let t = 1e-200;
        let result = zeta(KalkValue::Number(float!(1.0), float!(t), None)).unwrap();
        assert!((result.imaginary_to_f64() * t + 1.0).abs() < 1e-12);
    }
}
