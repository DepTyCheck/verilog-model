-- Seed: 3188964642405093831,15087613411792430773

entity qfneawfvh is
  port (bdreuvg : linkage integer; aqkhku : out boolean_vector(2 downto 4); unwrjhqwf : buffer time);
end qfneawfvh;

architecture cahpczgq of qfneawfvh is
  
begin
  
end cahpczgq;

library ieee;
use ieee.std_logic_1164.all;

entity cvcoq is
  port (vfhslliaxv : in std_logic_vector(2 to 1); xomau : out real);
end cvcoq;

architecture sidyyvcd of cvcoq is
  signal xdolixdueu : time;
  signal lqcujzj : boolean_vector(2 downto 4);
  signal mlxesjgqpr : integer;
  signal wnuwko : time;
  signal mjrlplp : boolean_vector(2 downto 4);
  signal glivnpxd : integer;
  signal wrfx : time;
  signal sduedqex : boolean_vector(2 downto 4);
  signal j : integer;
begin
  ucvrfj : entity work.qfneawfvh
    port map (bdreuvg => j, aqkhku => sduedqex, unwrjhqwf => wrfx);
  kn : entity work.qfneawfvh
    port map (bdreuvg => glivnpxd, aqkhku => mjrlplp, unwrjhqwf => wnuwko);
  fnetk : entity work.qfneawfvh
    port map (bdreuvg => mlxesjgqpr, aqkhku => lqcujzj, unwrjhqwf => xdolixdueu);
end sidyyvcd;

entity gzx is
  port (lbhaz : inout real; dqlzu : buffer real_vector(4 to 2); xb : out time; vyt : linkage real_vector(0 downto 3));
end gzx;

library ieee;
use ieee.std_logic_1164.all;

architecture bs of gzx is
  signal i : real;
  signal kazx : std_logic_vector(2 to 1);
begin
  zpuzslybp : entity work.cvcoq
    port map (vfhslliaxv => kazx, xomau => lbhaz);
  susecv : entity work.cvcoq
    port map (vfhslliaxv => kazx, xomau => i);
  
  -- Single-driven assignments
  xb <= xb;
  dqlzu <= (others => 0.0);
end bs;



-- Seed after: 2888590931849083258,15087613411792430773
