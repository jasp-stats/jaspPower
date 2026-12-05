import QtQuick
import JASP.Module

Upgrades
{
	component RenameOption: ChangeRename
	{
		condition: function(options) { return options[from] !== undefined && options[to] === undefined }
	}

	component BayesFactorUpgrade: Upgrade
	{
		fromVersion: "0.98.0"
		toVersion:   "0.98.1"

		RenameOption { from: "decisionProbabilities"; to: "evidenceProbabilities" }
		RenameOption { from: "designSampleSizeBasis"; to: "sampleSizeBasis" }
		ChangeJS
		{
			name: "sampleSizeBasis"
			condition: function(options) { return options.sampleSizeBasis === "eachDesignHypothesis" || options.sampleSizeBasis === "bothDesignHypotheses" }
			jsFunction: function(options) { return options.sampleSizeBasis === "eachDesignHypothesis" ? "eachHypothesis" : "bothHypotheses" }
		}
	}

	BayesFactorUpgrade
	{
		functionName: "BayesFactorDesign"
		RenameOption { from: "decisionProbabilitiesByEffectSize"; to: "evidenceProbabilitiesByEffectSize" }
		RenameOption { from: "decisionProbabilitiesBySampleSize"; to: "evidenceProbabilitiesBySampleSize" }
	}

	BayesFactorUpgrade
	{
		functionName: "BayesFactorSequentialDesign"
		RenameOption { from: "cumulativeDecisionProbabilities"; to: "cumulativeEvidenceProbabilities" }
		RenameOption { from: "cumulativeDecisionProbabilitiesPlot"; to: "cumulativeEvidenceProbabilitiesPlot" }
		RenameOption { from: "incrementalDecisionProbabilities"; to: "incrementalStoppingProbabilities" }
	}

	Upgrade
	{
		functionName: "BayesFactorDesign"
		fromVersion: "0.98.1"
		toVersion:   "0.98.2"
		ChangeJS
		{
			name: "nullPriorDistribution"
			condition: function(options) { return options.nullPriorDistribution === "direction" }
			jsFunction: function(options) { return "beta" }
		}
	}

	Upgrade
	{
		functionName: "BayesFactorSequentialDesign"
		fromVersion: "0.98.1"
		toVersion:   "0.98.2"
		ChangeJS
		{
			name: "nullPriorDistribution"
			condition: function(options) { return options.nullPriorDistribution === "directional" }
			jsFunction: function(options) { return "normal" }
		}
	}
}
