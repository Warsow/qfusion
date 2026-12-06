import QtQuick 2.12
import QtQuick.Controls 2.12
import QtQuick.Controls.Material 2.12
import QtQuick.Controls.Material.impl 2.12
import net.warsow 2.6

PathView {
    id: root
    interactive: false
    implicitHeight: UI.tabHeight

    signal switchingRequested(int index, bool rightToLeft)

    path: Path {
        startX: 0.5 * root.width
        startY: 0.5 * root.height
        PathLine { relativeX: +0.5 * root.width; relativeY: 0 }
        PathMove { relativeX: -1.0 * root.width; relativeY: 0 }
        PathLine { relativeX: +0.5 * root.width; relativeY: 0 }
    }

    Rectangle {
        id: underline
        height: 4
        radius: 1
        z: 2
        anchors.horizontalCenter: parent.horizontalCenter
        anchors.bottom: parent.bottom
        color: UI.ui.colorWithAlpha(Material.foreground, root.enabled ? 1.0 : 0.7)
        Component.onCompleted: growUnderlineAnim.start()
    }

    SequentialAnimation {
        id: growUnderlineAnim
        PropertyAction {
            target: underline
            property: "width"
            value: 0.0
        }
        PauseAnimation { duration: 200 }
        NumberAnimation {
            target: underline
            property: "width"
            from: 0.0
            to: 144
            duration: 100
        }
    }

    delegate: UITabButton {
        id: button

        text: (checked && !root.moving) ? (UI.headerTextPrefix + root.model[index]["text"] + UI.headerTextSuffix) : root.model[index]["text"]
        width: 144

        // Gets broken on first click, but still is helpful to highlight the current item initially
        checked: PathView.isCurrentItem
        clickableIfChecked: false

        leftPartSkewDegrees: 0.7 * UI.maxButtonBodySlantDegrees * ((x - 0.5 * root.width) / (0.5 * root.width))
        rightPartSkewDegrees: 0.7 * UI.maxButtonBodySlantDegrees * ((x + width - 0.5 * root.width) / (0.5 * root.width))

        readonly property real centerSkewFrac: (x + 0.5 * (width - root.width)) / (0.5 * root.width)

        // Note: centerSkewFrac never reaches 1.0, so we add an extra multiplier
        textSkewDegrees: centerSkewFrac * (hovered ? 1.25 : 0.9) * UI.maxButtonTextSlantDegrees
        flashAlignment: centerSkewFrac < 0.5 ? Qt.AlignRight : Qt.AlignLeft

        backgroundOpacity: hovered && !checked ? 1.0 : 0.0

        // Hacks to disable darkening of tab buttons under the "accept/decline" settings overlay
        textColor: UI.ui.colorWithAlpha(root.Material.foreground, root.enabled ? 1.0 : 0.7)

        onClicked: {
            console.assert(PathView.view && PathView.view.currentItem)
            if (!PathView.isCurrentItem) {
                const oldCurrentItemX = PathView.view.currentItem.x
                const oldItemX        = x
                UI.ui.playForwardSound()
                root.currentIndex = index
                growUnderlineAnim.stop()
                growUnderlineAnim.start()
                root.switchingRequested(index, oldItemX < oldCurrentItemX)
            }
        }
    }
}