//
// Copyright (C) 2013-2024 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls

Section
{
	expanded: true
	title: qsTr("Analysis Prior")
	columns: 2

	property string testValue: ""
	property bool supportsBinomial: false
	// The composite directional H₀ (θ ≤ θ₀ vs. θ > θ₀) is only available for sequential z-test designs with a normal prior
	property bool supportsDirectionalNull: false
	property bool isBinomial: supportsBinomial && testValue === "oneSampleProportion"
	property bool isContinuousZ: testValue.indexOf("ZTest") !== -1 || testValue === "generalZApproximation"
	property bool isTTest: testValue.indexOf("TTest") !== -1
	property bool usesPriorDirection: !isBinomial && !(isContinuousZ && analysisPriorDistribution.currentValue === "point")
	property bool isOneSided: usesPriorDirection && alternative.currentValue !== "twoSided"
	property bool offersDirectionalNull: supportsDirectionalNull && isContinuousZ && isOneSided && analysisPriorDistribution.currentValue === "normal"
	readonly property bool sharesNormalPrior: offersDirectionalNull && nullPriorDistribution.currentValue === "normal"
	readonly property bool sharesBetaPrior: isBinomial && nullPriorDistribution.currentValue === "beta"
	// two critical values per look (two-sided prior with spread): only then does exact integration over all regions matter
	property bool hasTwoCriticalValues: usesPriorDirection && !isOneSided

	component LinkedField: TextField
	{
		isBound: false
		editable: false
	}

	Group
	{
		title: qsTr("Prior Under H\u2080")
		columns: 3

		Text { Layout.columnSpan: 2; text: qsTr("Distribution:") }
		DropDown
		{
			name: "nullPriorDistribution"
			id:   nullPriorDistribution
			info: qsTr("Point fixes the parameter at the null value. Normal is available for a one-sided sequential z-test with a normal analysis prior. Beta is available for the fixed one-sample proportion test. Choosing Normal or Beta splits the shared distribution at the null value and renormalizes each side.")
			indexDefaultValue: 0
			label: ""
			enabled: isBinomial || offersDirectionalNull
			values: isBinomial ?
			[
				{ label: qsTr("Point"), value: "point" },
				{ label: qsTr("Beta"),  value: "beta"  }
			] :
			(offersDirectionalNull ?
			[
				{ label: qsTr("Point"),  value: "point"  },
				{ label: qsTr("Normal"), value: "normal" }
			] :
			[
				{ label: qsTr("Point"), value: "point" }
			])
		}

		Text { text: qsTr("Direction:"); visible: sharesNormalPrior }
		Text { text: (alternative.currentValue === "less" ? "θ ≥ " : "θ ≤ ") + nullValue.value; visible: sharesNormalPrior }
		LinkedField
		{
			visible: sharesNormalPrior
			fieldWidth: alternative.fieldWidth
			value: alternative.currentValue === "less" ? qsTr("Greater") : qsTr("Less")
		}

		Text { text: qsTr("Mean:"); visible: sharesNormalPrior }
		Text { text: "\u03BC"; visible: sharesNormalPrior }
		LinkedField
		{
			visible: sharesNormalPrior
			fieldWidth: normalMean.fieldWidth
			value: normalMean.value
		}

		Text { text: qsTr("Scale:"); visible: sharesNormalPrior }
		Text { text: "\u03C3"; visible: sharesNormalPrior }
		LinkedField
		{
			visible: sharesNormalPrior
			fieldWidth: normalScale.fieldWidth
			value: normalScale.value
		}

		Text { Layout.columnSpan: 2; text: qsTr("Restriction:"); visible: sharesBetaPrior }
		Text { text: "p ≤ p₀"; visible: sharesBetaPrior }

		Text { text: sharesNormalPrior ? qsTr("Cutoff:") : qsTr("Location:"); visible: !isBinomial }
		Text { text: sharesNormalPrior ? "\u03B8\u2080" : "\u03BC"; visible: !isBinomial }
		DoubleField
		{
			id: nullValue
			name: "nullValue"
			info: sharesNormalPrior ? qsTr("Value that separates the two directional hypotheses.") : qsTr("Parameter value specified by the null hypothesis.")
			defaultValue: 0
			negativeValues: true
			visible: !isBinomial
		}

		Text { text: sharesBetaPrior ? qsTr("Hypothesized proportion") : qsTr("Location:"); visible: isBinomial }
		Text { text: sharesBetaPrior ? "p\u2080" : "\u03BC"; visible: isBinomial }
		DoubleField
		{
			name: "nullProportion"
			info: qsTr("Proportion specified by the null hypothesis for the binomial test.")
			defaultValue: 0.5
			min: 0
			max: 1
			inclusive: JASP.None
			visible: isBinomial
		}
	}

	Group
	{
		title: sharesBetaPrior ? qsTr("Shared Prior") : qsTr("Prior Under H\u2081")
		columns: 3

		Text { Layout.columnSpan: 2; text: qsTr("Distribution:") }
		DropDown
		{
			name: "analysisPriorDistribution"
			id:   analysisPriorDistribution
			info: qsTr("Analysis prior used to compute the Bayes factor. With a directional null, the same distribution supplies the priors for both hypotheses before truncation.")
			indexDefaultValue: 0
			label: ""
			values: isBinomial ?
			[
				{ label: qsTr("Beta"), value: "beta" }
			] :
			(isContinuousZ ?
			[
				{ label: qsTr("Normal"),                  value: "normal"             },
				{ label: qsTr("Point"),                   value: "point"              },
				{ label: qsTr("Normal-moment (mode)"),    value: "normalMomentMode"   },
				{ label: qsTr("Normal-moment (spread)"),  value: "normalMomentSpread" }
			] :
			[
				{ label: qsTr("Cauchy"),    value: "cauchy" },
				{ label: qsTr("Student-t"), value: "t"      }
			])
		}

		Text
		{
			text: qsTr("Direction:")
			visible: usesPriorDirection
		}
		Text
		{
			text: isOneSided ? (isTTest ? "δ" : "θ") + (alternative.currentValue === "less" ? " < " : " > ") + nullValue.value : ""
			visible: usesPriorDirection
		}
		DropDown
		{
			name: "analysisPriorDirection"
			id:   alternative
			info: qsTr("For a one-sided alternative, H\u2081 uses values below (less) or above (greater) the null value. With a directional null, H\u2080 uses the opposite side. Distribution parameters refer to the prior before truncation.")
			startValue: "greater"
			visible: usesPriorDirection
			values: [
				{ label: qsTr("Two-sided"), value: "twoSided" },
				{ label: qsTr("Less"),      value: "less"     },
				{ label: qsTr("Greater"),   value: "greater"  }
			]
		}

		Text { text: qsTr("Location:"); visible: isContinuousZ && analysisPriorDistribution.currentValue === "point" }
		Text { text: "\u03BC"; visible: isContinuousZ && analysisPriorDistribution.currentValue === "point" }
		DoubleField
		{
			name: "analysisPriorLocation"
			info: qsTr("Point location of the H\u2081 analysis prior.")
			defaultValue: 0.5
			negativeValues: true
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "point"
		}

		Text { text: qsTr("Mean:"); visible: isContinuousZ && analysisPriorDistribution.currentValue === "normal" }
		Text { text: "\u03BC"; visible: isContinuousZ && analysisPriorDistribution.currentValue === "normal" }
		DoubleField
		{
			id: normalMean
			name: "analysisPriorMean"
			info: qsTr("Mean of the normal H\u2081 analysis prior.")
			defaultValue: 0
			negativeValues: true
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normal"
		}

		Text { text: qsTr("Scale:"); visible: isContinuousZ && analysisPriorDistribution.currentValue === "normal" }
		Text { text: "\u03C3"; visible: isContinuousZ && analysisPriorDistribution.currentValue === "normal" }
		DoubleField
		{
			id: normalScale
			name: "analysisPriorScale"
			info: qsTr("Scale of the normal analysis prior before truncation.")
			defaultValue: 0.707
			min: 0
			inclusive: JASP.None
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normal"
		}

		Text { text: qsTr("Spread:"); visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentSpread" }
		Text { text: "\u03C4"; visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentSpread" }
		DoubleField
		{
			name: "analysisPriorSpread"
			info: qsTr("Spread parameter of the non-local moment prior under H\u2081.")
			defaultValue: 0.354 // modes at 0.5 (= sqrt(2) * 0.354), like the mode parameterization
			min: 0
			inclusive: JASP.None
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentSpread"
		}

		Text { text: qsTr("Mode:"); visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentMode" }
		Text { text: "|m|"; visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentMode" }
		DoubleField
		{
			name: "analysisPriorMode"
			info: qsTr("Mode of the non-local moment prior under H\u2081.")
			defaultValue: 0.5
			min: 0
			inclusive: JASP.None
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentMode"
		}

		Text
		{
			Layout.columnSpan: 2
			text: isOneSided ? qsTr("Mode:") : qsTr("Modes:")
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentSpread"
		}
		Text
		{
			text: (isOneSided ? (alternative.currentValue === "less" ? "\u2212" : "+") : "\u00B1") + "\u221A2\u03C4"
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentSpread"
		}

		Text
		{
			Layout.columnSpan: 2
			text: qsTr("Back-computed spread:")
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentMode"
		}
		Text
		{
			text: "\u03C4 = |m|/\u221A2"
			visible: isContinuousZ && analysisPriorDistribution.currentValue === "normalMomentMode"
		}

		Text { text: qsTr("Location:"); visible: isTTest }
		Text { text: "\u03BC"; visible: isTTest }
		DoubleField
		{
			name: "tPriorLocation"
			info: qsTr("Location of the Cauchy or Student-t analysis prior under H\u2081.")
			defaultValue: 0
			negativeValues: true
			visible: isTTest
		}

		Text { text: qsTr("Scale:"); visible: isTTest }
		Text { text: "\u03C3"; visible: isTTest }
		DoubleField
		{
			name: "tPriorScale"
			info: qsTr("Scale of the Cauchy or Student-t analysis prior under H\u2081.")
			defaultValue: 0.707
			min: 0
			inclusive: JASP.None
			visible: isTTest
		}

		Text { text: qsTr("Degrees of freedom:"); visible: isTTest && analysisPriorDistribution.currentValue === "t" }
		Text { text: "df"; visible: isTTest && analysisPriorDistribution.currentValue === "t" }
		DoubleField
		{
			name: "tPriorDegreesOfFreedom"
			info: qsTr("Degrees of freedom of the Student-t analysis prior under H\u2081.")
			defaultValue: 1
			min: 0
			inclusive: JASP.None
			visible: isTTest && analysisPriorDistribution.currentValue === "t"
		}

		Text { text: qsTr("Successes:"); visible: isBinomial }
		Text { text: "a"; visible: isBinomial }
		DoubleField
		{
			name: "analysisPriorSuccesses"
			info: qsTr("Success parameter of the beta analysis prior before truncation.")
			defaultValue: 1
			min: 0
			inclusive: JASP.None
			visible: isBinomial
		}

		Text { text: qsTr("Failures:"); visible: isBinomial }
		Text { text: "b"; visible: isBinomial }
		DoubleField
		{
			name: "analysisPriorFailures"
			info: qsTr("Failure parameter of the beta analysis prior before truncation.")
			defaultValue: 1
			min: 0
			inclusive: JASP.None
			visible: isBinomial
		}
	}
}
