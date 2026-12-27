# home160 极速约束求解报告 (round28)

违反数 **74 -> 0**，全量求解 570.2ms，增量重解 39.8ms（扰动 sofa+0.8y, socket0离墙：2->0）

|类别|求解前|求解后|
|---|---|---|
|cabinet_door|2|0|
|cabinet_wall|6|0|
|door_swing|2|0|
|furniture_wall|5|0|
|heating_cabinet|4|0|
|opening_wall|13|0|
|passage|3|0|
|pipe_crossing|18|0|
|room_access|8|0|
|socket_wall|13|0|

## 求解动作

- room_access: 餐厅 自动加垭口 y5.2a@0.8 宽1.0 通客厅
- room_access: 厨房 自动加垭口 y7.6@0.8 宽1.0 通餐厅
- room_access: 次卧 自动加垭口 x10.4@0.8 宽1.0 通儿童房
- room_access: 书房 自动加垭口 x6.4@3.6 宽1.0 通客厅
- door_swing: frosted@y7.6 改开启方向
- furniture: bed_main 移(+0.00,-0.60) 避让门/通道/柜门
- furniture: bed_2 移(+0.00,-0.15) 避让门/通道/柜门
- furniture: toilet 移(+0.00,+0.30) 避让门/通道/柜门
- furniture: tub 移(+0.45,+0.00) 避让门/通道/柜门
- furniture: tub 移(+0.00,-0.60) 避让门/通道/柜门
- socket_wall: socket0 (1.00,0.15)->(1.00,0.12) 贴S墙面
- socket_wall: socket1 (5.50,0.15)->(5.50,0.12) 贴S墙面
- socket_wall: socket2 (0.15,4.00)->(0.12,4.00) 贴W墙面
- socket_wall: socket3 (6.25,4.50)->(6.28,4.50) 贴x6.4墙面
- socket_wall: socket4 (10.55,2.00)->(10.52,2.00) 贴x10.4墙面
- socket_wall: socket5 (15.85,2.00)->(15.88,2.00) 贴E墙面
- socket_wall: socket6 (15.85,8.00)->(15.88,8.00) 贴E墙面
- socket_wall: socket7 (10.55,8.00)->(10.52,8.00) 贴x10.4墙面
- socket_wall: socket8 台面插座抬高至1.15m 贴N墙面(2.00,9.88)
- socket_wall: socket9 (8.40,9.85)->(8.40,9.88) 贴N墙面
- socket_wall: socket10 (13.00,5.75)->(13.00,5.72) 贴y5.6墙面
- socket_wall: socket11 (7.00,3.55)->(7.00,3.52) 贴y3.4墙面
- pipe_crossing: 电管竖线x=3.2 抬高2.75->2.84 跨越横线(高差90mm)
- pipe_crossing: 电管竖线x=8.4 抬高2.75->2.84 跨越横线(高差90mm)
- pipe_crossing: 电管竖线x=13.2 抬高2.75->2.84 跨越横线(高差90mm)
- heating_cabinet: 盘管绕行固定柜体禁铺区(ward_main/ward_2/counter/shoe，柜前净距100mm，蛇形间距300-450mm) 111段
- pipe_crossing: 地暖盘管避让水管走廊(净距200mm) 111段->116段
