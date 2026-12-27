-- Seed: 6208107650729738100,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity fp is
  port (zrb : out boolean; dswtw : linkage std_logic_vector(1 downto 2));
end fp;

architecture onijwn of fp is
  
begin
  -- Single-driven assignments
  zrb <= TRUE;
end onijwn;

entity qsys is
  port (okduxduc : linkage string(1 to 4); nokho : out integer);
end qsys;

architecture tmodym of qsys is
  
begin
  -- Single-driven assignments
  nokho <= 2#010#;
end tmodym;

entity ziuw is
  port (obyedd : in real; uvskouiow : buffer real);
end ziuw;

architecture b of ziuw is
  signal qv : integer;
  signal irwqrbvj : string(1 to 4);
  signal cmjbx : integer;
  signal o : string(1 to 4);
begin
  zwtgi : entity work.qsys
    port map (okduxduc => o, nokho => cmjbx);
  oiwypsp : entity work.qsys
    port map (okduxduc => irwqrbvj, nokho => qv);
  
  -- Single-driven assignments
  uvskouiow <= 16#C_E_5_4.3BF21#;
end b;

entity uujm is
  port (tzefh : in time);
end uujm;

library ieee;
use ieee.std_logic_1164.all;

architecture sv of uujm is
  signal eecfdvplw : std_logic_vector(1 downto 2);
  signal joesgrzh : boolean;
  signal bbxmjrjt : std_logic_vector(1 downto 2);
  signal zqfrnoltf : boolean;
  signal nzqrn : real;
begin
  up : entity work.ziuw
    port map (obyedd => nzqrn, uvskouiow => nzqrn);
  yfwrf : entity work.fp
    port map (zrb => zqfrnoltf, dswtw => bbxmjrjt);
  empfiji : entity work.fp
    port map (zrb => joesgrzh, dswtw => eecfdvplw);
  
  -- Multi-driven assignments
  eecfdvplw <= (others => '0');
  bbxmjrjt <= bbxmjrjt;
  eecfdvplw <= bbxmjrjt;
end sv;



-- Seed after: 6277059413267424427,18332943743717102771
