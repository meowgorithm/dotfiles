pragma ComponentBehavior: Bound
import QtQuick

Item {
    id: root

    property string daemonState: "idle"
    property var audio: null
    property var theme: null
    readonly property bool recording: daemonState === "recording"
    readonly property bool transcribing: daemonState === "transcribing"
    readonly property var colors: theme && theme.config ? theme.config.colors : ({})
    readonly property real waveformNoiseFloor: 0.02
    property var peaks: Array(14).fill(0)

    onRecordingChanged: peaks = Array(14).fill(0)

    Connections {
        target: root.audio
        enabled: root.recording && root.audio !== null
        function onFrameReceived(peak, rms, vad, timestamp) {
            const gained = peak * 5.0;
            const level = Math.sqrt(Math.min(1, Math.max(0, (gained - root.waveformNoiseFloor) / (1 - root.waveformNoiseFloor))));
            root.peaks = root.peaks.slice(1).concat(Math.min(1, Math.max(0, level)));
        }
    }

    Rectangle {
        id: pill
        visible: root.recording || root.transcribing
        width: root.recording ? 222 : 198
        height: 56
        radius: height / 2
        anchors.horizontalCenter: parent.horizontalCenter
        y: Math.min(root.height - height - 24, root.height * 0.85)
        color: root.colors.background

        Row {
            anchors.centerIn: parent
            spacing: 12

            Text {
                visible: root.recording
                anchors.verticalCenter: parent.verticalCenter
                font.family: "Maple Mono NF CN"
                font.pixelSize: 22
                text: "\uDB80\uDF6C"
                color: root.colors.recording
            }

            Row {
                visible: root.recording
                anchors.verticalCenter: parent.verticalCenter
                height: 36
                spacing: 5

                Repeater {
                    model: root.peaks.length

                    Rectangle {
                        required property int index
                        anchors.verticalCenter: parent.verticalCenter
                        width: 4
                        height: 4 + 30 * root.peaks[index]
                        radius: width / 2
                        color: root.colors.foreground
                        Behavior on height { NumberAnimation { duration: 85 } }
                    }
                }
            }

            Item {
                id: spinner
                visible: root.transcribing
                anchors.verticalCenter: parent.verticalCenter
                width: 21
                height: width

                RotationAnimation on rotation {
                    running: spinner.visible
                    from: 0
                    to: 360
                    duration: 850
                    loops: Animation.Infinite
                }

                Repeater {
                    model: 8

                    Item {
                        required property int index
                        anchors.fill: parent
                        rotation: index * 45

                        Rectangle {
                            anchors.horizontalCenter: parent.horizontalCenter
                            width: 2
                            height: 5
                            radius: 1
                            color: root.colors.transcribing
                            opacity: 0.25 + parent.index * 0.1
                        }
                    }
                }
            }

            Text {
                visible: root.transcribing
                anchors.verticalCenter: parent.verticalCenter
                font.pixelSize: 16
                text: "Transcribing…"
                color: root.colors.foreground
            }
        }
    }
}
