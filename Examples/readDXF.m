function Z = readDXF(fileName)

fid = fopen(fileName);
for i = 1:147
    a = fgetl(fid);
end
for i = 1:100
    a = fgetl(fid);
    if strcmp(a,'EOF')
        break;
    end
    a = fgetl(fid);
    a = fgetl(fid);
    a = fgetl(fid);
    a = fgetl(fid);
    Z(i,1) = str2num(a);
    a = fgetl(fid);
    a = fgetl(fid);
    Z(i,2) = str2num(a);
    a = fgetl(fid);
    a = fgetl(fid);
    Z(i,3) = str2num(a);
    for j = 10:24
        a = fgetl(fid);
    end
end
fclose(fid);