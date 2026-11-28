import QtQuick 2.12
import QtQuick.Controls 2.12
import QtQuick.Controls.Material 2.12
import net.warsow 2.6

Item {
    property var currentValue
    property var chosenValue

    readonly property bool canProceed: _selectedIndex >= 0

    property var _chosenNickname
    property int _selectedIndex: -1

    readonly property string displayedString: {
        if (typeof(_chosenNickname) !== "undefined") {
            'Chosen <b>' + _chosenNickname + '</b> for this action'
        } else {
            ""
        }
    }

    ListView {
        anchors.centerIn: parent
        width: parent.width
        height: Math.min(contentHeight, parent.height)
        model: UI.playersModel
        spacing: UI.selectableLabelListSpacing
        delegate: SelectableLabel {
            width: root.width
            height: implicitHeight
            text: nickname
            selected: _selectedIndex === index
            onClicked: {
                chosenValue     = number
                _chosenNickname = nickname
                _selectedIndex  = index
            }
        }
    }
}