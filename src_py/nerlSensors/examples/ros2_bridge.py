"""
ROS 2 -> Nerlnet bridge: forwards robot topics as sensor samples.

    python3 -m nerlSensors.examples.ros2_bridge --url tcp://10.0.0.21:5555 \
        --topic /joint_states --type joint_states

Supported message types:
    joint_states  sensor_msgs/JointState  -> positions + velocities (+ efforts)
    imu           sensor_msgs/Imu         -> orientation(4) + angular vel(3) + linear acc(3)
    laser_scan    sensor_msgs/LaserScan   -> ranges (inf/nan replaced by range_max)
    image         sensor_msgs/Image       -> resized CHW float [0,1] (needs cv_bridge)

Source args: driver=tcp;port=5555;sample_size=<values per message>
(the bridge prints the sample size of the first message).
"""
import argparse
import math
import sys

from ..stream import open_stream


def _joint_states(msg):
    return list(msg.position) + list(msg.velocity) + list(msg.effort)


def _imu(msg):
    o, w, a = msg.orientation, msg.angular_velocity, msg.linear_acceleration
    return [o.x, o.y, o.z, o.w, w.x, w.y, w.z, a.x, a.y, a.z]


def _laser_scan(msg):
    return [r if math.isfinite(r) else msg.range_max for r in msg.ranges]


def main(argv=None):
    parser = argparse.ArgumentParser(description="ROS 2 topic -> Nerlnet sensor source")
    parser.add_argument("--url", required=True)
    parser.add_argument("--topic", required=True)
    parser.add_argument("--type", required=True, choices=["joint_states", "imu", "laser_scan", "image"])
    parser.add_argument("--width", type=int, default=64)
    parser.add_argument("--height", type=int, default=64)
    args = parser.parse_args(argv)
    try:
        import rclpy
        from rclpy.node import Node
        from sensor_msgs.msg import Image, Imu, JointState, LaserScan
    except ImportError:
        print("ROS 2 (rclpy, sensor_msgs) is required: source /opt/ros/<distro>/setup.bash", file=sys.stderr)
        return 1

    converters = {"joint_states": (JointState, _joint_states), "imu": (Imu, _imu),
                  "laser_scan": (LaserScan, _laser_scan)}
    if args.type == "image":
        from cv_bridge import CvBridge
        import cv2
        bridge = CvBridge()

        def _image(msg):
            img = cv2.resize(bridge.imgmsg_to_cv2(msg, "rgb8"), (args.width, args.height))
            return (img.transpose(2, 0, 1).reshape(-1) / 255.0).tolist()
        converters["image"] = (Image, _image)
    msg_type, convert = converters[args.type]

    class Bridge(Node):
        def __init__(self):
            super().__init__("nerlnet_sensor_bridge")
            self.stream = None
            self.create_subscription(msg_type, args.topic, self.on_msg, 10)

        def on_msg(self, msg):
            sample = convert(msg)
            if self.stream is None:
                self.get_logger().info(f"sample_size={len(sample)} -> use source args sample_size={len(sample)}")
                self.stream = open_stream(args.url, (len(sample),))
            self.stream.send(sample)

    rclpy.init()
    node = Bridge()
    try:
        rclpy.spin(node)
    except KeyboardInterrupt:
        pass
    finally:
        if node.stream:
            node.stream.close()
        rclpy.shutdown()
    return 0


if __name__ == "__main__":
    sys.exit(main())
