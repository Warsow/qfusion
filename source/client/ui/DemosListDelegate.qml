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

    property real baseLabelMargins

    QtObject {
        id: impl

        property bool compact

        readonly property bool highlighted: root.selected || root.containsMouse

        readonly property real leftmostLabelLeftMargin: _beacon.width + _beacon.anchors.leftMargin + baseLabelMargins
        // In compact state, prefer a value in-between for best appearance.
        // In regular state, match the expected value so the column gets properly aligned to the column title.
        readonly property real rightmostLabelRightMargin: compact ? 0.5 * (impl.leftmostLabelLeftMargin + baseLabelMargins) : baseLabelMargins

        readonly property real flashWidthOvershoot: 6.0
        readonly property real flashHeightOvershoot: 6.0

        readonly property real extraWidthOnMouseOver: 2.0
        readonly property real extraHeightOnMouseOver: 2.0
        readonly property real extraWidthOnFlash: 2.0
        readonly property real extraHeightOnFlash: 4.0
    }

    onCompactChanged: {
        // StateChangeScropt-based approach doesn't seem to work, hence we use the intermediate variable
        flashAnim.stop()
        leaveAnim.stop()
        impl.compact = compact
    }

    transitions: Transition {
        id: transition
        AnchorAnimation { duration: 67 }
    }

    // Note: Should not conflict with flash anims
    // TODO: Embed within the transition?
    Behavior on height {
        SmoothedAnimation { duration: 67 }
    }

    Rectangle {
        id: _background
        anchors.centerIn: parent
        // Gets broken on first anim activation
        width: parent.width
        height: parent.height
        radius: 4
        opacity: impl.highlighted ? 0.2 : 0.0
        color: impl.highlighted ? Qt.lighter(Material.background, 2.5) : Material.background
        Behavior on color { ColorAnimation { duration: 100 } }
        Behavior on opacity { SmoothedAnimation { duration: 67 } }
    }

    Rectangle {
        id: _beacon
        anchors.left: _background.left
        anchors.leftMargin: width
        anchors.verticalCenter: _background.verticalCenter
        width: 4
        height: _background.height - 2 * width
        radius: 2
        opacity: selected ? 1.0 : 0.0
        color: selected ? Material.accent : Material.background
        Behavior on color { ColorAnimation { duration: 100 } }
        Behavior on opacity { SmoothedAnimation { duration: 67 } }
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
            if (!transition.running) {
                leaveAnim.stop()
                flashAnim.start()
            }
        } else {
            demoNameLabel.leave()
            serverNameLabel.leave()
            mapNameLabel.leave()
            gametypeLabel.leave()
            timestampLabel.leave()
            tagsLabel.leave()
            if (!transition.running) {
                flashAnim.stop()
                startLeaveAnim()
            }
        }
    }

    onClicked: {
        if (!transition.running) {
            demoNameLabel.flash()
            serverNameLabel.flash()
            mapNameLabel.flash()
            gametypeLabel.flash()
            timestampLabel.flash()
            tagsLabel.flash()
            if (root.state === "compact") {
                leaveAnim.stop()
                flashAnim.start()
            }
        }
    }

    SequentialAnimation {
        id: flashAnim
        ParallelAnimation {
            NumberAnimation {
                target: _background
                property: "width"
                from: root.width
                to: root.width + impl.extraWidthOnMouseOver + impl.extraWidthOnFlash
                duration: 50
            }
            NumberAnimation {
                target: _background
                property: "height"
                from: root.height
                to: root.height + impl.extraHeightOnMouseOver + impl.extraHeightOnFlash
                duration: 50
            }
        }
        ParallelAnimation {
            NumberAnimation {
                target: _background
                property: "width"
                from: root.width + impl.extraWidthOnMouseOver + impl.extraWidthOnFlash
                to: root.width + impl.extraWidthOnMouseOver
                duration: 125
            }
            NumberAnimation {
                target: _background
                property: "height"
                from: root.height + impl.extraHeightOnMouseOver + impl.extraHeightOnFlash
                to: root.height + impl.extraHeightOnMouseOver
                duration: 125
            }
        }
        onRunningChanged: {
            if (!running && !root.containsMouse && !transition.running) {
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

    states: [
        State {
            name: "linear"
            when: !impl.compact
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
                anchors.leftMargin: baseLabelMargins
                width: demoColumnWidth
                font.weight: Font.Medium
                font.capitalization: Font.Normal
            }
            PropertyChanges {
                target: serverNameLabel
                anchors.leftMargin: baseLabelMargins
                font.weight: Font.Medium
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
            when: impl.compact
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
                anchors.leftMargin: impl.leftmostLabelLeftMargin
                width: root.width - timestampLabel.implicitWidth - 24
                font.capitalization: Font.AllUppercase
                font.weight: Font.Bold
            }
            PropertyChanges {
                target: serverNameLabel
                anchors.leftMargin: impl.leftmostLabelLeftMargin
                font.capitalization: Font.MixedCase
                font.weight: Font.Normal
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
        anchors.margins: baseLabelMargins
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: impl.flashWidthOvershoot
        maxFlashHeightOvershoot: impl.flashHeightOvershoot
        horizontalAlignment: Qt.AlignLeft
        font.weight: Font.Medium
        maximumLineCount: 1
        elide: Text.ElideRight
        text: demoName
    }
    UIFlashLabel {
        id: serverNameLabel
        width: serverColumnWidth
        anchors.margins: baseLabelMargins
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: impl.flashWidthOvershoot
        maxFlashHeightOvershoot: impl.flashHeightOvershoot
        font.weight: Font.Medium
        maximumLineCount: 1
        elide: Text.ElideRight
        text: serverName
    }
    UIFlashLabel {
        id: mapNameLabel
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: impl.flashWidthOvershoot
        maxFlashHeightOvershoot: impl.flashHeightOvershoot
        anchors.margins: baseLabelMargins
        font.weight: Font.Medium
        maximumLineCount: 1
        elide: Text.ElideRight
        text: mapName
    }
    UIFlashLabel {
        id: gametypeLabel
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: impl.flashWidthOvershoot
        maxFlashHeightOvershoot: impl.flashHeightOvershoot
        anchors.margins: baseLabelMargins
        anchors.rightMargin: impl.rightmostLabelRightMargin
        font.weight: Font.Medium
        maximumLineCount: 1
        elide: Text.ElideRight
        text: gametype
    }
    UIFlashLabel {
        id: timestampLabel
        width: timestampColumnWidth
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: impl.flashWidthOvershoot
        maxFlashHeightOvershoot: impl.flashHeightOvershoot
        anchors.margins: baseLabelMargins
        anchors.rightMargin: impl.rightmostLabelRightMargin
        horizontalAlignment: Qt.AlignRight
        font.weight: Font.Medium
        text: timestamp
    }
    UIFlashLabel {
        id: tagsLabel
        extraFontSpacingOnHover: 0.0
        maxFlashWidthOvershoot: impl.flashWidthOvershoot
        maxFlashHeightOvershoot: impl.flashHeightOvershoot
        anchors.left: parent.left
        anchors.top: serverNameLabel.bottom
        anchors.margins: baseLabelMargins
        anchors.leftMargin: impl.leftmostLabelLeftMargin
        width: parent.width
        maximumLineCount: 1
        elide: Text.ElideRight
        text: tags
        opacity: 0.7
    }
}