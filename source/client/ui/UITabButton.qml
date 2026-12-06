import QtQuick 2.12
import QtQuick.Controls 2.12
import QtQuick.Controls.Material 2.12
import net.warsow 2.6

Item {
    id: root
    width: implicitWidth
    height: implicitHeight

    implicitWidth: label.implicitWidth
    implicitHeight: UI.regularSlantedButtonHeight

    signal clicked()

    property bool checked
    property bool clickableIfChecked: true
    property real textSkewDegrees: 0.0

    property alias hovered: mouseArea.containsMouse

    property alias text: label.text

    property alias leftPartSkewDegrees: _background.leftPartSkewDegrees
    property alias rightPartSkewDegrees: _background.rightPartSkewDegrees
    property alias flashAlignment: label.flashAlignment

    property alias textColor: label.color

    property alias backgroundOpacity: _background.opacity
    property alias backgroundRadius: _background.radius

    property real extraWidthOnMouseOver: 12.0
    property real extraHeightOnMouseOver: 2.0

    property real extraWidthOnFlash: 12.0
    property real extraHeightOnFlash: 2.0

    SequentialAnimation {
        id: flashAnim
        ParallelAnimation {
            NumberAnimation {
                target: _background
                property: "width"
                from: root.width
                to: root.width + root.extraWidthOnMouseOver + root.extraWidthOnFlash
                duration: 50
            }
            NumberAnimation {
                target: _background
                property: "height"
                from: root.height
                to: root.height + root.extraHeightOnMouseOver + root.extraHeightOnFlash
                duration: 50
            }
        }
        ParallelAnimation {
            NumberAnimation {
                target: _background
                property: "width"
                from: root.width + root.extraWidthOnMouseOver + root.extraWidthOnFlash
                to: root.width + root.extraWidthOnMouseOver
                duration: 125
            }
            NumberAnimation {
                target: _background
                property: "height"
                from: root.height + root.extraHeightOnMouseOver + root.extraHeightOnFlash
                to: root.height + root.extraHeightOnMouseOver
                duration: 125
            }
        }
        onRunningChanged: {
            if (!running && !mouseArea.containsMouse) {
                startLeaveAnim()
            }
        }
    }
    ParallelAnimation {
        id: leaveAnim
        NumberAnimation {
            id: leaveWidthAnim
            target: _background
            property: "width"
            to: root.width
            duration: 125
        }
        NumberAnimation {
            id: leaveHeightAnim
            target: _background
            property: "height"
            to: root.height
            duration: 125
        }
    }
    function startLeaveAnim() {
        leaveWidthAnim.from = _background.width
        leaveHeightAnim.from = _background.height
        leaveAnim.start()
    }

    SlantedBackground {
        id: _background
        anchors.centerIn: parent
        // Note: width/height bindings provide initial values and get broken by animations
        width: parent.width
        height: parent.height
        fillColor: checked || mouseArea.containsMouse ? Material.accent : Material.background
        opacity: checked || mouseArea.containsMouse ? 1.0 : 0.0
        Behavior on fillColor { ColorAnimation { duration: 150 } }
        Behavior on opacity { SmoothedAnimation { duration: 150 } }
        radius: 4
    }

    UIFlashLabel {
        id: label
        anchors.fill: parent
        horizontalAlignment: Qt.AlignHCenter
        verticalAlignment: Qt.AlignVCenter
        font.capitalization: Font.AllUppercase
        font.weight: Font.Black
        transform: Matrix4x4 { matrix: UI.ui.makeSkewXMatrix(label.height, root.textSkewDegrees) }
    }

    MouseArea {
        id: mouseArea
        hoverEnabled: true
        anchors.fill: parent
        onClicked: {
            if (!checked || clickableIfChecked) {
                label.flash()
                root.clicked()
            }
        }
        onContainsMouseChanged: {
            let checkLeaveAnim = false
            if (!checked || clickableIfChecked) {
                if (containsMouse) {
                    UI.ui.playHoverSound()
                    label.enter()
                } else {
                    label.leave()
                    checkLeaveAnim = true
                }
            } else if (!clickableIfChecked) {
                // Reset the hovered state for non-clickableIfChecked labels which become checked
                // TODO: Figure out something less hacky?
                if (!containsMouse && label._hovered) {
                    label.leave()
                    checkLeaveAnim = true
                }
            }
            if (checkLeaveAnim && flashAnim.running) {
                startLeaveAnim()
            }
        }
    }
}
