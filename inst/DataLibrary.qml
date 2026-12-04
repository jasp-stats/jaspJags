import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Reproducibility Project")
		description:	qsTr("A reanalysis of the data from the Reproducibility project using JAGS. <br><br> The example JASP file demonstrates an analysis with JAGS.<br><br> <i>Data from the Open Science Collaboration (2015).</i>")
		path:			"examples/ReproducibilityProject.jasp"
		dataFile:		"examples/ReproducibilityProject.csv"
	}
}
