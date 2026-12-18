-- Seed: 12143344997819856263,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity natfrbqm is
  port (kt : linkage std_logic_vector(2 downto 3); bzekwmq : out std_logic_vector(4 downto 2));
end natfrbqm;

architecture fwaydje of natfrbqm is
  
begin
  -- Multi-driven assignments
  bzekwmq <= "WWZ";
end fwaydje;

library ieee;
use ieee.std_logic_1164.all;

entity oihwms is
  port (xokcyro : linkage time; inxovr : in character; cymykl : out std_logic_vector(0 to 1); anl : out boolean_vector(4 downto 1));
end oihwms;

library ieee;
use ieee.std_logic_1164.all;

architecture epmrxl of oihwms is
  signal c : std_logic_vector(2 downto 3);
  signal hduncl : std_logic_vector(2 downto 3);
  signal vmbtqmpxgd : std_logic_vector(4 downto 2);
  signal rqed : std_logic_vector(2 downto 3);
begin
  hscrgk : entity work.natfrbqm
    port map (kt => rqed, bzekwmq => vmbtqmpxgd);
  erj : entity work.natfrbqm
    port map (kt => hduncl, bzekwmq => vmbtqmpxgd);
  gxpgmuai : entity work.natfrbqm
    port map (kt => c, bzekwmq => vmbtqmpxgd);
  
  -- Single-driven assignments
  anl <= anl;
  
  -- Multi-driven assignments
  c <= (others => '0');
  c <= c;
  cymykl <= ('U', 'X');
end epmrxl;



-- Seed after: 2307724810247844315,11247572906553390835
