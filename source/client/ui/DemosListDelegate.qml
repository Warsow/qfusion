import QtQuick 2.12
import QtQuick.Controls 2.12
import QtQuick.Controls.Material 2.12
import net.warsow 2.6

MouseArea {
    id: root
    height: compact ? UI.demoCompactRowHeight : UI.demoWideRowHeight
    hoverEnabled: true

    property bool compact
    property bool selected

    property string demoName
    property string serverName
    property string mapName
    property string gametype
    property string timestamp
    // TODO: An eager retrieval of tags is bad, check whether using a lazy binding (?) to a model property is possible
    property string tags

    property real demoColumnWidth
    property real serverColumnWidth
    property real mapColumnWidth
    property real gametypeColumnWidth
    property real timestampColumnWidth

    property real labelMargins

    readonly property real leftmostLabelLeftMargin: _beacon.width + labelMargins

    readonly property real flashWidthOvershoot: 6.0
    readonly property real flashHeightOvershoot: 6.0

    transitions: Transition {
        AnchorAnimation { duration: 67 }
    }

    Behavior on height {
        NumberAnimation { duration: 67 }
    }

    Rectangle {
        id: _background
        anchors.fill: parent
        radius: 4
        opacity: selected || containsMouse ? 0.2 : 0.0
        color: selected || containsMouse ? Qt.lighter(Material.background, 2.5) : Material.background
        Behavior on color { ColorAnimation { duration: 100 } }
        Behavior on opacity { SmoothedAnimation { duration: 100 } }
    }

    Rectangle {
        id: _beacon
        anchors.left: _background.left
        anchors.verticalCenter: _background.verticalCenter
        width: 4
        height: selected ? _background.height - 16 : 0
        radius: 2
        opacity: selected ? 1.0 : 0.0
        color: selected ? Material.accent : Material.background
        Behavior on height { SmoothedAnimation { duration: 100 } }
        Behavior on color { ColorAnimation { duration: 100 } }
        Behavior on opacity { SmoothedAnimation { duration: 100 } }
    }

    onContainsMouseChanged: {
        if (containsMouse) {
            UI.ui.playHoverSound()
            demoNameLabel.enter()
            serverNameLabel.enter()
            mapNameLabel.enter()
            gametypeLabel.enter()
            timestampLabel.enter()
            tagsLabel.enter()
        } else {
            demoNameLabel.leave()
            serverNameLabel.leave()
            mapNameLabel.leave()
            gametypeLabel.leave()
            timestampLabel.leave()
            tagsLabel.leave()
        }
    }

    onClicked: {
        demoNameLabel.flash()
        serverNameLabel.flash()
        mapNameLabel.flash()
        gametypeLabel.flash()
        timestampLabel.flash()
        tagsLabel.flash()
    }

    states: [
        State {
            name: "linear"
            when: !compact
            AnchorChanges {
                target: demoNameLabel
                anchors.left: root.left
                anchors.right: undefined
                anchors.top: undefined
                anchors.bottom: undefined
                anchors.verticalCenter: root.verticalCenter
            }
            AnchorChanges {
                target: serverNameLabel
                anchors.left: demoNameLabel.right
                anchors.right: undefined
                anchors.top: undefined
                anchors.bottom: undefined
                anchors.verticalCenter: root.verticalCenter
            }
            AnchorChanges {
                target: mapNameLabel
                anchors.left: serverNameLabel.right
                anchors.right: undefined
                anchors.top: undefined
                anchors.bottom: undefined
                anchors.verticalCenter: root.verticalCenter
            }
            AnchorChanges {
                target: gametypeLabel
                anchors.left: mapNameLabel.right
                anchors.right: undefined
                anchors.top: undefined
                anchors.bottom: undefined
                anchors.verticalCenter: root.verticalCenter
            }
            AnchorChanges {
                target: timestampLabel
                anchors.left: undefined
                anchors.right: root.right
                anchors.top: undefined
                anchors.bottom: undefined
                anchors.verticalCenter: root.verticalCenter
            }
            PropertyChanges {
                target: demoNameLabel
                anchors.leftMargin: labelMargins
                width: demoColumnWidth
                font.weight: Font.Medium
                font.capitalization: Font.Normal
            }
            PropertyChanges {
                target: serverNameLabel
                anchors.leftMargin: labelMargins
                horizontalAlignment: Qt.AlignHCenter
                font.weight: Font.Medium
                elide: Text.ElideMiddle
            }
            PropertyChanges {
                target: mapNameLabel
                width: mapColumnWidth
                font.weight: Font.Medium
            }
            PropertyChanges {
                target: gametypeLabel
                width: gametypeColumnWidth
                font.weight: Font.Medium
            }
            PropertyChanges {
                target: timestampLabel
                font.weight: Font.Medium
            }
            PropertyChanges {
                target: tagsLabel
                visible: false
            }
        },
        State {
            name: "compact"
            when: compact
            AnchorChanges {
                target: demoNameLabel
                anchors.left: root.left
                anchors.right: undefined
                anchors.top: root.top
                anchors.bottom: undefined
                anchors.verticalCenter: undefined
            }
            AnchorChanges {
                target: serverNameLabel
                anchors.left: root.left
                anchors.right: undefined
                anchors.top: demoNameLabel.bottom
                anchors.bottom: undefined
                anchors.verticalCenter: undefined
            }
            AnchorChanges {
                target: mapNameLabel
                anchors.left: undefined
                anchors.right: gametypeLabel.left
                anchors.top: timestampLabel.bottom
                anchors.bottom: undefined
                anchors.verticalCenter: undefined
            }
            AnchorChanges {
                target: gametypeLabel
                anchors.left: undefined
                anchors.right: root.right
                anchors.top: timestampLabel.bottom
                anchors.bottom: undefined
                anchors.verticalCenter: undefined
            }
            AnchorChanges {
                target: timestampLabel
                anchors.left: undefined
                anchors.right: root.right
                anchors.top: root.top
                anchors.bottom: undefined
                anchors.verticalCenter: undefined
            }
            PropertyChanges {
                target: demoNameLabel
                anchors.leftMargin: leftmostLabelLeftMargin
                width: root.width - timestampLabel.implicitWidth - 24
                font.capitalization: Font.AllUppercase
                font.weight: Font.Bold
            }
            PropertyChanges {
                target: serverNameLabel
                anchors.leftMargin: leftmostLabelLeftMargin
                horizontalAlignment: Qt.AlignLeft
                font.capitalization: Font.MixedCase
                font.weight: Font.Normal
                elide: Text.ElideRight
            }
            PropertyChanges {
                target: mapNameLabel
                font.capitalization: Font.MixedCase
                width: mapNameLabel.implicitWidth
                font.weight: Font.Normal
            }
            PropertyChanges {
                target: gametypeLabel
                font.capitalization: Font.MixedCase
                width: gametypeLabel.implicitWidth
                font.weight: Font.Normal
            }
            PropertyChanges {
                target: timestampLabel
                font.weight: Font.Bold
            }
            PropertyChanges {
                target: tagsLabel
                visible: true
            }
        }
    ]

    state: "linear"

    UIFlashLabel {
        id: demoNameLabel
        anchors.margins: labelMargins
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: root.flashWidthOvershoot
        maxFlashHeightOvershoot: root.flashHeightOvershoot
        horizontalAlignment: Qt.AlignLeft
        font.weight: Font.Medium
        elide: Text.ElideRight
        text: demoName
    }
    UIFlashLabel {
        id: serverNameLabel
        width: serverColumnWidth
        anchors.margins: labelMargins
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: root.flashWidthOvershoot
        maxFlashHeightOvershoot: root.flashHeightOvershoot
        horizontalAlignment: Qt.AlignHCenter
        font.weight: Font.Medium
        text: serverName
    }
    UIFlashLabel {
        id: mapNameLabel
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: root.flashWidthOvershoot
        maxFlashHeightOvershoot: root.flashHeightOvershoot
        anchors.margins: labelMargins
        horizontalAlignment: Qt.AlignHCenter
        font.weight: Font.Medium
        text: mapName
    }
    UIFlashLabel {
        id: gametypeLabel
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: root.flashWidthOvershoot
        maxFlashHeightOvershoot: root.flashHeightOvershoot
        anchors.margins: labelMargins
        horizontalAlignment: Qt.AlignHCenter
        font.weight: Font.Medium
        text: gametype
    }
    UIFlashLabel {
        id: timestampLabel
        width: timestampColumnWidth
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: root.flashWidthOvershoot
        maxFlashHeightOvershoot: root.flashHeightOvershoot
        anchors.margins: labelMargins
        horizontalAlignment: Qt.AlignRight
        font.weight: Font.Medium
        text: timestamp
    }
    UIFlashLabel {
        id: tagsLabel
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: root.flashWidthOvershoot
        maxFlashHeightOvershoot: root.flashHeightOvershoot
        anchors.left: parent.left
        anchors.top: serverNameLabel.bottom
        anchors.margins: labelMargins
        anchors.leftMargin: leftmostLabelLeftMargin
        width: parent.width
        maximumLineCount: 1
        elide: Text.ElideMiddle
        text: tags
        opacity: 0.7
    }
}