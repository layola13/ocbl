import sys
from PIL import Image
ov=Image.open(sys.argv[1]).convert('RGB')  # 256 x 4096 stacked
ref=Image.open('/home/hatch/workspace/ocbl-submit/demos/head/1000042428_0_bd3x.jpg').convert('RGB')
out=Image.new('RGB',(1024,2048))
for i in range(16):
    r,c=divmod(i,4)
    out.paste(ref.crop((c*256,r*256,c*256+256,r*256+256)),(c*256,r*512))
    out.paste(ov.crop((0,i*256,256,i*256+256)),(c*256,r*512+256))
out.thumbnail((768,1536)); out.save(sys.argv[2])
print(sys.argv[2],out.size)
