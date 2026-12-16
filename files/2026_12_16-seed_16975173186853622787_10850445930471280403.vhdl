-- Seed: 16975173186853622787,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity zvj is
  port (xfwwl : in std_logic_vector(2 downto 2); rly : in std_logic; ezolpsms : buffer std_logic_vector(2 downto 0));
end zvj;

architecture jjq of zvj is
  
begin
  -- Multi-driven assignments
  ezolpsms <= ezolpsms;
  ezolpsms <= ezolpsms;
  ezolpsms <= ezolpsms;
end jjq;

library ieee;
use ieee.std_logic_1164.all;

entity uwiyp is
  port (la : out time; wnrmogcoy : inout integer; rzttcefdh : inout std_logic);
end uwiyp;

library ieee;
use ieee.std_logic_1164.all;

architecture zfosirry of uwiyp is
  signal czinzcnfzl : std_logic;
  signal enslve : std_logic;
  signal pbfbqpl : std_logic_vector(2 downto 0);
  signal zjhaxwrs : std_logic_vector(2 downto 2);
begin
  sdvd : entity work.zvj
    port map (xfwwl => zjhaxwrs, rly => rzttcefdh, ezolpsms => pbfbqpl);
  mtwxqp : entity work.zvj
    port map (xfwwl => zjhaxwrs, rly => enslve, ezolpsms => pbfbqpl);
  cogm : entity work.zvj
    port map (xfwwl => zjhaxwrs, rly => rzttcefdh, ezolpsms => pbfbqpl);
  chmyq : entity work.zvj
    port map (xfwwl => zjhaxwrs, rly => czinzcnfzl, ezolpsms => pbfbqpl);
end zfosirry;

library ieee;
use ieee.std_logic_1164.all;

entity ukk is
  port ( vcsuqwmib : in integer_vector(2 downto 0)
  ; gt : linkage severity_level
  ; njtjm : inout severity_level
  ; ehxauxwp : buffer std_logic_vector(4 to 2)
  );
end ukk;

architecture pflo of ukk is
  
begin
  -- Single-driven assignments
  njtjm <= njtjm;
  
  -- Multi-driven assignments
  ehxauxwp <= "";
  ehxauxwp <= ehxauxwp;
  ehxauxwp <= "";
  ehxauxwp <= "";
end pflo;

library ieee;
use ieee.std_logic_1164.all;

entity siwykuanb is
  port (qdgm : in integer; ugrsv : buffer std_logic);
end siwykuanb;

library ieee;
use ieee.std_logic_1164.all;

architecture re of siwykuanb is
  signal djlxmjoa : std_logic_vector(2 downto 0);
  signal rs : std_logic;
  signal r : std_logic_vector(2 downto 2);
  signal grckvrjymn : std_logic_vector(4 to 2);
  signal axtk : severity_level;
  signal nm : severity_level;
  signal dkr : integer_vector(2 downto 0);
begin
  ffocy : entity work.ukk
    port map (vcsuqwmib => dkr, gt => nm, njtjm => axtk, ehxauxwp => grckvrjymn);
  keqab : entity work.zvj
    port map (xfwwl => r, rly => rs, ezolpsms => djlxmjoa);
  
  -- Single-driven assignments
  dkr <= (1_1_1_2_2, 4_3_0_0_3, 16#B#);
  
  -- Multi-driven assignments
  rs <= ugrsv;
  grckvrjymn <= "";
  ugrsv <= ugrsv;
end re;



-- Seed after: 14655055222208443549,10850445930471280403
