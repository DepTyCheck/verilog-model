-- Seed: 1758304898838265710,14000770986744136287

entity hcxmdmci is
  port (d : out time_vector(0 to 4); ib : out time);
end hcxmdmci;

architecture zrdpnod of hcxmdmci is
  
begin
  -- Single-driven assignments
  ib <= ib;
  d <= (1 hr, 1040.0_0 fs, 16#A5EE.99# ps, 3 sec, 00104.0_4_0_2_2 ns);
end zrdpnod;

library ieee;
use ieee.std_logic_1164.all;

entity p is
  port (nnzvhjzrve : out std_logic_vector(3 downto 0));
end p;

architecture lxnzkxcqqt of p is
  
begin
  -- Multi-driven assignments
  nnzvhjzrve <= ('-', 'W', '0', 'Z');
  nnzvhjzrve <= "W1XU";
end lxnzkxcqqt;

entity y is
  port (pyfdfavlf : in integer; hhhgciiip : linkage integer; xihrvzhxft : linkage integer; fulq : in integer);
end y;

library ieee;
use ieee.std_logic_1164.all;

architecture rxikdrpi of y is
  signal ysx : std_logic_vector(3 downto 0);
  signal zsqekwh : time;
  signal vlko : time_vector(0 to 4);
begin
  f : entity work.hcxmdmci
    port map (d => vlko, ib => zsqekwh);
  jp : entity work.p
    port map (nnzvhjzrve => ysx);
  
  -- Multi-driven assignments
  ysx <= ('H', 'H', 'U', '-');
  ysx <= "W11H";
  ysx <= ysx;
  ysx <= "WLU0";
end rxikdrpi;

library ieee;
use ieee.std_logic_1164.all;

entity qwxbxn is
  port (er : out time; ymzwfrvve : buffer std_logic_vector(1 to 0));
end qwxbxn;

architecture buhzhxshn of qwxbxn is
  signal hlpmrlub : integer;
  signal xlhpvzkfr : integer;
  signal rqjdpoga : integer;
  signal jhi : integer;
  signal vbgylarf : integer;
  signal iwafhcrlj : integer;
  signal hxukehaj : time_vector(0 to 4);
begin
  jtjtlads : entity work.hcxmdmci
    port map (d => hxukehaj, ib => er);
  zddpwzta : entity work.y
    port map (pyfdfavlf => iwafhcrlj, hhhgciiip => vbgylarf, xihrvzhxft => iwafhcrlj, fulq => vbgylarf);
  wwwnoslshf : entity work.y
    port map (pyfdfavlf => vbgylarf, hhhgciiip => jhi, xihrvzhxft => rqjdpoga, fulq => jhi);
  ygmavztjr : entity work.y
    port map (pyfdfavlf => xlhpvzkfr, hhhgciiip => hlpmrlub, xihrvzhxft => xlhpvzkfr, fulq => xlhpvzkfr);
end buhzhxshn;



-- Seed after: 13248960993841978444,14000770986744136287
