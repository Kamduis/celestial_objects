//! Provides types for units to be used for celestial objects and distances.




//=============================================================================
// Crates


use std::fmt;
use std::iter::Sum;
use std::ops::{Add, Sub, Mul, Div};

use thiserror::Error;

use crate::calc;




//=============================================================================
// Errors


#[derive( Error, Debug )]
pub enum TemperatureError {
	#[error( "Temperature cannot be ever lower than 0 K" )]
	TempTooLow,
}




//=============================================================================
// Engineering notationuse std::fmt;


/// Represents a number that can be printed in nice engineering notation.
struct Eng( f64 );

impl Eng {
	fn eng( &self, precision: usize ) -> String {
		if self.0 == 0.0 {
			return format!( "{:.*}×10⁰", precision, 0.0 );
		}

		// NaN, inf or -inf
		if self.0.is_nan() {
			return format!( "{}", self.0 );
		} else if self.0.is_infinite() {
			let sign = if self.0.is_sign_negative() { "-" } else { "" };
			return format!( "{}∞", sign );
		}

		// Exponent rounded down to a multiple of 3
		let mut exp = ( self.0.abs().log10().floor() as i32 ).div_euclid( 3 ) * 3;
		let mut mantissa = self.0 / 10_f64.powi( exp );

		// Rounding can push the mantissa to 1000 (e.g. 999.9996 at precision 3).
		if format!( "{:.*}", precision, mantissa ).trim_start_matches( '-' ).starts_with( "1000" ) {
			exp += 3;
			mantissa /= 1000.0;
		}

		format!( "{:.*}×10{}", precision, mantissa, superscript( exp ) )
	}
}

impl From<f64> for Eng {
	fn from( val: f64 ) -> Self {
		Self( val )
	}
}

impl From<Eng> for f64 {
	fn from( val: Eng ) -> Self {
		val.0
	}
}

impl fmt::Display for Eng {
	fn fmt( &self, f: &mut fmt::Formatter ) -> fmt::Result {
		let precision = f.precision().unwrap_or( 3 );
		write!( f, "{}", self.eng( precision ) )
	}
}




//=============================================================================
// Exponents


/// Returns Unicode superscript number as string.
fn superscript( val: i32 ) -> String {
	let digits_superscript = [ '⁰', '¹', '²', '³', '⁴', '⁵', '⁶', '⁷', '⁸', '⁹' ];

	let mut res = if val.is_negative() {
		"⁻".to_string()
	} else {
		"".to_string()
	};
	for chr in val.abs().to_string().chars() {
		let idx = chr.to_digit( 10 ).unwrap() as usize;
		let digit = digits_superscript[idx];
		res.push( digit );
	}
	res
}




//=============================================================================
// Units


/// Representing a length that can be expressed in different units.
#[derive( Clone, Copy, PartialEq, PartialOrd, Debug )]
pub struct Length( f64 );

impl Length {
	/// A `Length` of 0 m.
	pub const ZERO: Length = Self( 0.0 );

	/// Creates a new `Length` from meter.
	pub fn from_meter( val: f64 ) -> Self {
		Self( val )
	}

	/// Creates a new `Length` from astronomical units.
	pub fn from_au( val: f64 ) -> Self {
		Self( val * calc::ASTRONOMICAL_UNIT )
	}

	/// Creates a new `Length` from a factor of the radius of Sol.
	pub fn from_radius_sol( val: f64 ) -> Self {
		Self( val * calc::RADIUS_SOL )
	}

	/// Creates a new `Length` from a factor of the radius of Terra.
	pub fn from_radius_terra( val: f64 ) -> Self {
		Self( val * calc::RADIUS_TERRA )
	}

	/// Creates a new `Length` from a factor of the radius of Luna.
	pub fn from_radius_luna( val: f64 ) -> Self {
		Self( val * calc::RADIUS_TERRA )
	}

	/// Returns the length in meter.
	pub fn meter( &self ) -> f64 {
		self.0
	}

	/// Returns the length in astronomical units.
	pub fn au( &self ) -> f64 {
		self.0 / calc::ASTRONOMICAL_UNIT
	}

	/// Returns the length in relation to the radius of Sol.
	pub fn radius_sol( &self ) -> f64 {
		self.0 / calc::RADIUS_SOL
	}

	/// Returns the length in relation to the radius of Terra.
	pub fn radius_terra( &self ) -> f64 {
		self.0 / calc::RADIUS_TERRA
	}

	/// Returns the length in relation to the radius of Luna.
	pub fn radius_luna( &self ) -> f64 {
		self.0 / calc::RADIUS_LUNA
	}

	/// Raises the `Length` to an integer power.
	pub fn powi( &self, n: i32 ) -> Self {
		Self::from( self.0.powi( n ) )
	}
}

impl From<f32> for Length {
	/// Creating a new `Length` from a number assuming it represents a length in meter.
	fn from( value: f32 ) -> Self {
		Self( f64::from( value ) )
	}
}

impl From<f64> for Length {
	/// Creating a new `Length` from a number assuming it represents a length in meter.
	fn from( value: f64 ) -> Self {
		Self( value )
	}
}

impl Add for Length {
	type Output = Self;

	fn add( self, rhs: Self ) -> Self {
		Self::from( self.0 + rhs.0 )
	}
}

impl Sub for Length {
	type Output = Self;

	fn sub( self, rhs: Self ) -> Self {
		Self::from( self.0 - rhs.0 )
	}
}

impl Mul<f64> for Length {
	type Output = Self;

	fn mul( self, rhs: f64 ) -> Self {
		Self::from( self.0 * rhs )
	}
}

impl Mul<Length> for f64 {
	type Output = Length;

	fn mul( self, rhs: Self::Output ) -> Self::Output {
		Length::from( self * rhs.0 )
	}
}

impl Div for Length {
	type Output = f64;

	fn div( self, rhs: Self ) -> f64 {
		self.0 / rhs.0
	}
}

impl Div<f64> for Length {
	type Output = Self;

	fn div( self, rhs: f64 ) -> Self {
		Self::from( self.0 / rhs )
	}
}

impl Sum<Self> for Length {
	fn sum<I>( iter: I ) -> Self
	where
		I: Iterator<Item = Self>,
	{
		iter.fold( Self( 0.0 ), |x, y| Self( x.0 + y.0 ) )
	}
}


/// Representing a mass that can be expressed in different units.
#[derive( Clone, Copy, PartialEq, PartialOrd, Debug )]
pub struct Mass( f64 );

impl Mass {
	/// A `Mass` of 0 kg.
	pub const ZERO: Mass = Self( 0.0 );

	/// Creates a new `Mass` from a factor of the mass of Sol.
	pub fn from_mass_sol( val: f64 ) -> Self {
		Self( val * calc::MASS_SOL )
	}

	/// Creates a new `Mass` from a factor of the mass of Jupiter.
	pub fn from_mass_jupiter( val: f64 ) -> Self {
		Self( val * calc::MASS_JUPITER )
	}

	/// Creates a new `Mass` from a factor of the mass of Terra.
	pub fn from_mass_terra( val: f64 ) -> Self {
		Self( val * calc::MASS_TERRA )
	}

	/// Creates a new `Mass` from a factor of the mass of Luna (the moon of Terra).
	pub fn from_mass_luna( val: f64 ) -> Self {
		Self( val * calc::MASS_LUNA )
	}

	/// Returns the mass in kg.
	pub fn kg( &self ) -> f64 {
		self.0
	}

	/// Returns a String with the mass in kg in engineering notation.
	pub fn format_kg_eng( &self ) -> String {
		Eng::from( self.0 ).to_string()
	}

	/// Returns the mass in relation to the mass of Sol.
	pub fn sol( &self ) -> f64 {
		self.0 / calc::MASS_SOL
	}

	/// Returns the mass in relation to the mass of Jupiter.
	pub fn jupiter( &self ) -> f64 {
		self.0 / calc::MASS_JUPITER
	}

	/// Returns the mass in relation to the mass of Terra.
	pub fn terra( &self ) -> f64 {
		self.0 / calc::MASS_TERRA
	}

	/// Returns the mass in relation to the mass of Luna.
	pub fn luna( &self ) -> f64 {
		self.0 / calc::MASS_LUNA
	}

	/// Raises the `Mass` to an integer power.
	pub fn powi( &self, n: i32 ) -> Self {
		Self::from( self.0.powi( n ) )
	}
}

impl From<f32> for Mass {
	/// Creating a new `Mass` from a number assuming it represents a mass in kg.
	fn from( value: f32 ) -> Self {
		Self( f64::from( value ) )
	}
}

impl From<f64> for Mass {
	/// Creating a new `Mass` from a number assuming it represents a mass in kg.
	fn from( value: f64 ) -> Self {
		Self( value )
	}
}

impl Add for Mass {
	type Output = Self;

	fn add( self, rhs: Self ) -> Self {
		Self::from( self.0 + rhs.0 )
	}
}

impl Sub for Mass {
	type Output = Self;

	fn sub( self, rhs: Self ) -> Self {
		Self::from( self.0 - rhs.0 )
	}
}

impl Mul<f64> for Mass {
	type Output = Self;

	fn mul( self, rhs: f64 ) -> Self {
		Self::from( self.0 * rhs )
	}
}

impl Mul<Mass> for f64 {
	type Output = Mass;

	fn mul( self, rhs: Self::Output ) -> Self::Output {
		Mass::from( self * rhs.0 )
	}
}

impl Div for Mass {
	type Output = f64;

	fn div( self, rhs: Self ) -> f64 {
		self.0 / rhs.0
	}
}

impl Div<f64> for Mass {
	type Output = Self;

	fn div( self, rhs: f64 ) -> Self {
		Self::from( self.0 / rhs )
	}
}

impl Sum<Self> for Mass {
	fn sum<I>( iter: I ) -> Self
	where
		I: Iterator<Item = Self>,
	{
		iter.fold( Self( 0.0 ), |x, y| Self( x.0 + y.0 ) )
	}
}


/// Representing an acceleration.
#[cfg( feature = "travel" )]
#[derive( Clone, Copy, PartialEq, PartialOrd, Debug )]
pub struct Acceleration( f64 );

#[cfg( feature = "travel" )]
impl Acceleration {
	/// An `Acceleration` of 0 m/s².
	pub const ZERO: Self = Self( 0.0 );

	/// Earth surface gravitation in m/s².
	const GRAV_EARTH: f64 = 9.80665;

	/// Creates a new `Acceleration` from `val` in m/s².
	pub fn new( val: f64 ) -> Self {
		Self( val )
	}

	/// Creates a new `Acceleration` from a factor of the surface gravity of Terra.
	pub fn from_g( val: f64 ) -> Self {
		Self( val * Self::GRAV_EARTH )
	}

	/// Returns the acceleration in m/s² as `f64`.
	pub fn as_f64( &self ) -> f64 {
		self.0
	}

	/// Returns the acceleration in relation to the surface gravity of Terra.
	pub fn g( &self ) -> f64 {
		self.0 / Self::GRAV_EARTH
	}
}

#[cfg( feature = "travel" )]
impl From<f32> for Acceleration {
	/// Creating a new `Acceleration` from a number assuming it represents an acceleration in m/s².
	fn from( value: f32 ) -> Self {
		Self( value.into() )
	}
}

#[cfg( feature = "travel" )]
impl From<f64> for Acceleration {
	/// Creating a new `Acceleration` from a number assuming it represents an acceleration in m/s².
	fn from( value: f64 ) -> Self {
		Self( value )
	}
}

#[cfg( feature = "travel" )]
impl Add for Acceleration {
	type Output = Self;

	fn add( self, rhs: Self ) -> Self {
		Self( self.0 + rhs.0 )
	}
}

#[cfg( feature = "travel" )]
impl Sub for Acceleration {
	type Output = Self;

	fn sub( self, rhs: Self ) -> Self {
		Self( self.0 - rhs.0 )
	}
}

#[cfg( feature = "travel" )]
impl Mul<f64> for Acceleration {
	type Output = Self;

	fn mul( self, rhs: f64 ) -> Self {
		Self( self.0 * rhs )
	}
}

#[cfg( feature = "travel" )]
impl Mul<Acceleration> for f64 {
	type Output = Acceleration;

	fn mul( self, rhs: Self::Output ) -> Self::Output {
		Acceleration( self * rhs.0 )
	}
}

#[cfg( feature = "travel" )]
impl Div for Acceleration {
	type Output = f64;

	fn div( self, rhs: Self ) -> f64 {
		self.0 / rhs.0
	}
}

#[cfg( feature = "travel" )]
impl Div<f64> for Acceleration {
	type Output = Self;

	fn div( self, rhs: f64 ) -> Self {
		Self( self.0 / rhs )
	}
}


/// Represents a temperature. The inner value is in Kelvin.
#[derive( Clone, Copy, PartialEq, Default, Debug )]
pub struct Temperature ( f32 );

impl Temperature {
	/// The offset between °C and Kelvin.
	const OFFSET_CELSIUS: f32 = 273.15;

	/// A `Temperature` of 0 K.
	pub const ZERO: Self = Self( 0.0 );

	/// Creates a new `Temperature` from `val` in °C.
	///
	/// If the temperature would be lower than 0 K, this returns an error.
	pub fn from_celsius( val: f32 ) -> Result<Self, TemperatureError> {
		if val < -Self::OFFSET_CELSIUS {
			return Err( TemperatureError::TempTooLow );
		}

		Ok( Self( val + Self::OFFSET_CELSIUS ) )
	}

	/// Creates a new `Temperature` from `val` in Kelvin.
	///
	/// If the temperature would be lower than 0 K, this returns an error.
	pub fn from_kelvin( val: f32 ) -> Result<Self, TemperatureError> {
		if val < 0.0 {
			return Err( TemperatureError::TempTooLow );
		}

		Ok( Self( val ) )
	}

	/// Returns the temperature in Kelvin.
	pub fn kelvin( &self ) -> f32 {
		self.0
	}

	/// Returns the temperature in °C.
	pub fn celsius( &self ) -> f32 {
		self.0 - Self::OFFSET_CELSIUS
	}

	/// Returns the temperature difference from self to `temp_2` as temperature points.
	pub fn difference( &self, temp_2: Self ) -> f32 {
		self.0 - temp_2.0
	}

	/// Returns a temperature with linear interpolation between `self` and `temp_2` at position `s`.
	///
	/// * `s` = 0 -> `self`
	/// * `s` = 1.0 -> `temp_2`
	///
	/// # Arguments
	/// * `s` The point of interpolation.
	///
	/// # Returns
	/// The interpolated temperature.
	pub fn lerp( &self, temp_2: Self, s: f32 ) -> Result<Temperature, TemperatureError> {
		if s == 0.0 {
			return Ok( self.clone() );
		} else if s == 1.0 {
			return Ok( temp_2 );
		}

		let res = s * temp_2.difference( self.clone() ) + self.0;

		Ok( Self::from_kelvin( res )? )
	}

	/// Returns a LaTeX-command printing the temperature with the unit Kelvin.
	#[cfg( feature = "tex" )]
	pub fn to_latex_kelvin( &self ) -> String {
		format!( "\\qty{{{:.1}}}{{\\kelvin}}", self.kelvin() )
	}

	/// Returns a LaTeX-command printing the temperature with the unit °C.
	#[cfg( feature = "tex" )]
	pub fn to_latex_celsius( &self ) -> String {
		format!( "\\qty{{{:.1}}}{{\\degreeCelsius}}", self.celsius() )
	}
}

/// Addition of temperatures is not supported. This represents the addition of temperature points to an existing temperature.
///
/// **Note:** Temperatures cannot be lower than 0 K. Any addition of negative temperature points that would result in a temperaturee of negative Kelvin will saturate to 0.0 K.
///
/// * 15.0 K + 5.0 = 20.0 K
/// * 32.0°C + 5.0 = 37.0°C
///
/// * 15.0 K + 32°C 🗲
/// * 15.0°C + 32°C 🗲
impl Add<f32> for Temperature {
	type Output = Self;

	fn add( self, rhs: f32 ) -> Self {
		Self( self.0 + rhs )
	}
}

/// Subtraction of temperatures is not supported. This represents the subtraction of temperature points to an existing temperature.
///
/// **Note:** Temperatures cannot be lower than 0 K. Any subtraction of temperature points that would result in a temperaturee of negative Kelvin will saturate to 0.0 K.
///
/// * 15.0 K - 5.0 = 20.0 K
/// * 32.0°C - 5.0 = 27.0°C
///
/// * 15.0 K - 32°C 🗲
/// * 15.0°C - 32°C 🗲
impl Sub<f32> for Temperature {
	type Output = Self;

	fn sub( self, rhs: f32 ) -> Self {
		let res = self.0 - rhs;
		if res < 0.0 {
			Self::ZERO
		} else {
			Self( res )
		}
	}
}




//=============================================================================
// Testing


#[cfg( test )]
mod tests {
	use super::*;

	#[test]
	fn test_superscript() {
		assert_eq!( superscript( 1 ), "¹" );
		assert_eq!( superscript( 11 ), "¹¹" );
		assert_eq!( superscript( 30 ), "³⁰" );
		assert_eq!( superscript( -30 ), "⁻³⁰" );
	}

	#[test]
	fn test_engineering_notation() {
		assert_eq!( Eng::from( f64::NAN ).to_string(), "NaN".to_string() );
		assert_eq!( Eng::from( f64::INFINITY ).to_string(), "∞".to_string() );
		assert_eq!( Eng::from( -f64::INFINITY ).to_string(), "-∞".to_string() );
		assert_eq!( Eng::from( 0.0 ).to_string(), "0.000×10⁰".to_string() );
		assert_eq!( Eng::from( 1.0 ).to_string(), "1.000×10⁰".to_string() );
		assert_eq!( Eng::from( -1.0 ).to_string(), "-1.000×10⁰".to_string() );
		assert_eq!( Eng::from( 1.3e9 ).to_string(), "1.300×10⁹".to_string() );
		assert_eq!( Eng::from( 12345.0 ).to_string(), "12.345×10³".to_string() );
		assert_eq!( Eng::from( 0.00012 ).to_string(), "120.000×10⁻⁶".to_string() );
		assert_eq!( Eng::from( 999999.9 ).to_string(), "1.000×10⁶".to_string() );
		assert_eq!( format!( "{:.2}", Eng::from( 1.3e9 ) ), "1.30×10⁹".to_string() );
		assert_eq!( format!( "{:.1}", Eng::from( 234567.0 ) ), "234.6×10³".to_string() );
	}

	#[test]
	fn test_temp_units() {
		assert!( Temperature::from_kelvin( -1.0 ).is_err() );
		assert!( Temperature::from_celsius( -273.16 ).is_err() );

		assert_eq!( Temperature::from_celsius( 0.0 ).unwrap(), Temperature::from_kelvin( 273.15 ).unwrap() );
		assert_eq!( Temperature::from_celsius( 100.0 ).unwrap(), Temperature::from_kelvin( 373.15 ).unwrap() );
		assert_eq!( Temperature::from_celsius( 21.0 ).unwrap(), Temperature::from_kelvin( 294.15 ).unwrap() );
		assert_eq!( Temperature::from_kelvin( 0.0 ).unwrap(), Temperature::from_celsius( -273.15 ).unwrap() );
		assert_eq!( Temperature::from_kelvin( 100.0 ).unwrap(), Temperature::from_celsius( -173.15 ).unwrap() );
	}

	#[test]
	fn test_temp_differences() {
		assert_eq!( Temperature::from_celsius( 0.0 ).unwrap().difference( Temperature::from_kelvin( 273.15 ).unwrap() ), 0.0 );
		assert_eq!( Temperature::from_celsius( 200.0 ).unwrap().difference( Temperature::from_celsius( 100.0 ).unwrap() ), 100.0 );
		assert_eq!( Temperature::from_celsius( 100.0 ).unwrap().difference( Temperature::from_celsius( 200.0 ).unwrap() ), -100.0 );
	}

	#[test]
	fn test_temp_lerp() {
		assert_eq!(
			Temperature::from_celsius( 0.0 ).unwrap()
				.lerp( Temperature::from_celsius( 100.0 ).unwrap(), 0.0 ).unwrap(),
			Temperature::from_celsius( 0.0 ).unwrap()
		);
		assert_eq!(
			Temperature::from_celsius( 0.0 ).unwrap()
				.lerp( Temperature::from_celsius( 100.0 ).unwrap(), 1.0 ).unwrap(),
			Temperature::from_celsius( 100.0 ).unwrap()
		);
		assert_eq!(
			Temperature::from_celsius( 0.0 ).unwrap()
				.lerp( Temperature::from_celsius( 100.0 ).unwrap(), 0.5 ).unwrap(),
			Temperature::from_celsius( 50.0 ).unwrap()
		);
		assert_eq!(
			Temperature::from_celsius( 0.0 ).unwrap()
				.lerp( Temperature::from_celsius( 100.0 ).unwrap(), 2.0 ).unwrap(),
			Temperature::from_celsius( 200.0 ).unwrap()
		);
		assert_eq!(
			Temperature::from_celsius( 0.0 ).unwrap()
				.lerp( Temperature::from_celsius( 100.0 ).unwrap(), -1.0 ).unwrap(),
			Temperature::from_celsius( -100.0 ).unwrap()
		);

		assert_eq!( Temperature::from_kelvin( 0.0 ).unwrap().lerp( Temperature::from_kelvin( 100.0 ).unwrap(), 0.0 ).unwrap(), Temperature::from_kelvin( 0.0 ).unwrap() );
		assert_eq!( Temperature::from_kelvin( 0.0 ).unwrap().lerp( Temperature::from_kelvin( 100.0 ).unwrap(), 1.0 ).unwrap(), Temperature::from_kelvin( 100.0 ).unwrap() );
		assert_eq!( Temperature::from_kelvin( 0.0 ).unwrap().lerp( Temperature::from_kelvin( 100.0 ).unwrap(), 0.5 ).unwrap(), Temperature::from_kelvin( 50.0 ).unwrap() );
		assert_eq!( Temperature::from_kelvin( 0.0 ).unwrap().lerp( Temperature::from_kelvin( 100.0 ).unwrap(), 2.0 ).unwrap(), Temperature::from_kelvin( 200.0 ).unwrap() );
		assert!( Temperature::from_kelvin( 0.0 ).unwrap().lerp( Temperature::from_kelvin( 100.0 ).unwrap(), -1.0 ).is_err() );
	}
}
