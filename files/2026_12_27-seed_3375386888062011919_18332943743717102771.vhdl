-- Seed: 3375386888062011919,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity hpbwfdps is
  port (k : out time; wbeoo : out std_logic_vector(2 downto 0); w : inout real);
end hpbwfdps;

architecture oxhv of hpbwfdps is
  
begin
  -- Multi-driven assignments
  wbeoo <= "H0L";
  wbeoo <= wbeoo;
  wbeoo <= ('-', '-', 'U');
  wbeoo <= ('1', '-', 'X');
end oxhv;

library ieee;
use ieee.std_logic_1164.all;

entity slmwsdjo is
  port (kzuypnub : linkage boolean_vector(0 to 1); elhetq : out integer; tpudeyouw : inout std_logic_vector(2 downto 4); dxswiku : in real);
end slmwsdjo;

library ieee;
use ieee.std_logic_1164.all;

architecture uiissc of slmwsdjo is
  signal rrmfhnpcg : real;
  signal trbftspb : std_logic_vector(2 downto 0);
  signal nolw : time;
  signal lc : real;
  signal ekase : std_logic_vector(2 downto 0);
  signal xyqdkcf : time;
begin
  qxlezt : entity work.hpbwfdps
    port map (k => xyqdkcf, wbeoo => ekase, w => lc);
  zd : entity work.hpbwfdps
    port map (k => nolw, wbeoo => trbftspb, w => rrmfhnpcg);
end uiissc;

library ieee;
use ieee.std_logic_1164.all;

entity xllzqivsmz is
  port (kzd : out std_logic_vector(1 downto 3); nmuuubf : buffer time; ektytucjt : out std_logic_vector(0 to 3));
end xllzqivsmz;

architecture zpntr of xllzqivsmz is
  signal vvbkzcm : real;
  signal z : integer;
  signal oxf : boolean_vector(0 to 1);
begin
  mxiya : entity work.slmwsdjo
    port map (kzuypnub => oxf, elhetq => z, tpudeyouw => kzd, dxswiku => vvbkzcm);
  
  -- Multi-driven assignments
  kzd <= (others => '0');
end zpntr;



-- Seed after: 474439455863189550,18332943743717102771
