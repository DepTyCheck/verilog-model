-- Seed: 2759884412051939294,15087613411792430773

entity dkrq is
  port (yfuk : buffer real; zb : buffer bit);
end dkrq;

architecture xgsfmmstu of dkrq is
  
begin
  
end xgsfmmstu;

library ieee;
use ieee.std_logic_1164.all;

entity zh is
  port (akal : buffer integer; iaexnkawlv : buffer real; zwhcgg : out std_logic_vector(3 downto 4));
end zh;

architecture hwytxbxdv of zh is
  signal ge : bit;
  signal srqmwgzxj : real;
  signal dzbtsexuov : bit;
  signal sopveoc : real;
begin
  njvesnsh : entity work.dkrq
    port map (yfuk => sopveoc, zb => dzbtsexuov);
  gnlrurth : entity work.dkrq
    port map (yfuk => srqmwgzxj, zb => ge);
  
  -- Single-driven assignments
  iaexnkawlv <= srqmwgzxj;
  akal <= akal;
end hwytxbxdv;

entity gzqs is
  port (m : buffer integer);
end gzqs;

library ieee;
use ieee.std_logic_1164.all;

architecture yuqbeywg of gzqs is
  signal tfcdkjjelt : bit;
  signal axt : real;
  signal wxe : std_logic_vector(3 downto 4);
  signal wj : real;
  signal kaobdr : integer;
begin
  nvjeqg : entity work.zh
    port map (akal => kaobdr, iaexnkawlv => wj, zwhcgg => wxe);
  elulqnegbo : entity work.dkrq
    port map (yfuk => axt, zb => tfcdkjjelt);
  
  -- Single-driven assignments
  m <= kaobdr;
  
  -- Multi-driven assignments
  wxe <= "";
  wxe <= (others => '0');
  wxe <= wxe;
end yuqbeywg;

entity tk is
  port (rylkxtda : buffer boolean_vector(3 downto 2));
end tk;

architecture gblu of tk is
  signal h : bit;
  signal ovo : real;
begin
  m : entity work.dkrq
    port map (yfuk => ovo, zb => h);
end gblu;



-- Seed after: 5598224737557477796,15087613411792430773
