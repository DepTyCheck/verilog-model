-- Seed: 5474658111521425961,7483803100266808925

entity utlprkebnq is
  port (byydsayei : linkage real);
end utlprkebnq;

architecture fhf of utlprkebnq is
  
begin
  
end fhf;

library ieee;
use ieee.std_logic_1164.all;

entity gxl is
  port (nq : linkage time; exbcdxxon : linkage real; ckhwz : inout integer_vector(0 to 3); xyvqkzwq : buffer std_logic);
end gxl;

architecture jj of gxl is
  signal heznu : real;
  signal p : real;
begin
  crvdfsodap : entity work.utlprkebnq
    port map (byydsayei => p);
  hmykuq : entity work.utlprkebnq
    port map (byydsayei => exbcdxxon);
  iiqeezz : entity work.utlprkebnq
    port map (byydsayei => heznu);
  
  -- Multi-driven assignments
  xyvqkzwq <= 'Z';
  xyvqkzwq <= xyvqkzwq;
  xyvqkzwq <= 'Z';
  xyvqkzwq <= xyvqkzwq;
end jj;

library ieee;
use ieee.std_logic_1164.all;

entity qjyecspxdc is
  port (x : in std_logic; bccakosqgg : buffer time);
end qjyecspxdc;

architecture vqdmdv of qjyecspxdc is
  signal v : real;
begin
  fl : entity work.utlprkebnq
    port map (byydsayei => v);
  
  -- Single-driven assignments
  bccakosqgg <= 1 fs;
end vqdmdv;

entity clhpqsml is
  port (lszpxfuto : buffer boolean; dsdi : out time);
end clhpqsml;

library ieee;
use ieee.std_logic_1164.all;

architecture pxzbtqq of clhpqsml is
  signal xysjxtxwy : real;
  signal rglwjqnxdg : time;
  signal v : std_logic;
begin
  ykbrnenxkh : entity work.qjyecspxdc
    port map (x => v, bccakosqgg => rglwjqnxdg);
  ava : entity work.utlprkebnq
    port map (byydsayei => xysjxtxwy);
  
  -- Single-driven assignments
  dsdi <= rglwjqnxdg;
  lszpxfuto <= lszpxfuto;
  
  -- Multi-driven assignments
  v <= 'U';
  v <= v;
  v <= '1';
  v <= 'U';
end pxzbtqq;



-- Seed after: 11419400927443420159,7483803100266808925
