import QtQuick 2.12
import QtQuick.Controls 2.12
import QtQuick.Controls.Material 2.12
import net.warsow 2.6

Item {
    id: root

    property string text
    property bool selected

    property int horizontalAlignment: Qt.AlignHCenter

    property alias font: label.font

    implicitWidth: label.implicitWidth
    implicitHeight: label.implicitHeight

    signal clicked()

    // Used to hack text offset of boolean callvote option selector
    property real backgroundSideMargin: 8.0

    readonly property real _highlightExtent: 28
    readonly property bool _highlighted: root.enabled && (root.selected || mouseArea.containsMouse)

    // TODO: Make it private
    state: "centered"
    states: [
        State {
            name: "centered"
            when: root.horizontalAlignment === Qt.AlignHCenter
            PropertyChanges {
                target: _background
                width: label.implicitWidth + 2 * root._highlightExtent
                leftPartSkewDegrees: -0.5 * UI.maxButtonBodySlantDegrees
                rightPartSkewDegrees: +0.5 * UI.maxButtonBodySlantDegrees
            }
            AnchorChanges {
                target: _background
                anchors.horizontalCenter: root.horizontalCenter
                anchors.right: undefined
                anchors.left: undefined
            }
            AnchorChanges {
                target: label
                anchors.horizontalCenter: root.horizontalCenter
                anchors.right: undefined
                anchors.left: undefined
            }
        },
        State {
            name: "leftAligned"
            when: root.horizontalAlignment === Qt.AlignLeft
            PropertyChanges {
                target: _background
                width: label.implicitWidth + root._highlightExtent - anchors.leftMargin
                leftPartSkewDegrees: 0.0
                // TODO: Should we increase it to the max?
                rightPartSkewDegrees: +0.7 * UI.maxButtonBodySlantDegrees
            }
            AnchorChanges {
                target: _background
                anchors.verticalCenter: undefined
                anchors.left: root.left
                anchors.right: undefined
            }
            AnchorChanges {
                target: label
                anchors.verticalCenter: undefined
                anchors.left: root.left
                anchors.right: undefined
            }
        },
        State {
            name: "rightAligned"
            when: root.horizontalAlignment === Qt.AlignRight
            PropertyChanges {
                target: _background
                width: label.implicitWidth + root._highlightExtent - anchors.rightMargin
                // TODO: Should we increase it to the max?
                leftPartSkewDegrees: -0.7 * UI.maxButtonBodySlantDegrees
                rightPartSkewDegrees: 0.0
            }
            AnchorChanges {
                target: _background
                anchors.verticalCenter: undefined
                anchors.left: undefined
                anchors.right: root.right
            }
            AnchorChanges {
                target: label
                anchors.verticalCenter: undefined
                anchors.left: undefined
                anchors.right: root.right
            }
        }
    ]

    MouseArea {
        id: mouseArea
        enabled: root.enabled
        hoverEnabled: true
        anchors.fill: label
        onClicked: {
            label.flash()
            root.clicked()
        }
        onContainsMouseChanged: {
            if (containsMouse) {
                UI.ui.playHoverSound()
                label.enter()
            } else {
                label.leave()
            }
        }
    }

    SlantedBackground {
        id: _background
        anchors.verticalCenter: root.verticalCenter
        // Unused in centered state
        anchors.leftMargin: -root.backgroundSideMargin
        anchors.rightMargin: -root.backgroundSideMargin
        height: root.height + 12
        opacity: root._highlighted ? 1.0 : 0.0
        fillColor: enabled ? (root._highlighted ? Material.accent : Material.background) : "grey"
        Behavior on fillColor { ColorAnimation { duration: 150 } }
        Behavior on opacity { SmoothedAnimation { duration: 150 } }
        Behavior on leftPartSkewDegrees { SmoothedAnimation { duration: 150 } }
        Behavior on rightPartSkewDegrees { SmoothedAnimation { duration: 150 } }
        transitions: Transition { AnchorAnimation { duration: 150 } }
        radius: 4
    }

    UIFlashLabel {
        id: label
        // TODO: Clip?
        width: implicitWidth
        height: implicitHeight
        flashAlignment: root.horizontalAlignment
        // TODO: This is currently redundant
        horizontalAlignment: root.horizontalAlignment
        font.weight: Font.ExtraBold
        font.capitalization: Font.AllUppercase
        color: Material.foreground
        opacity: root.enabled ? 1.0 : 0.7
        style: root.enabled && !root._highlighted ? Text.Raised : Text.Normal
        text: root.text
        transitions: Transition { AnchorAnimation { duration: 150 } }
    }
}