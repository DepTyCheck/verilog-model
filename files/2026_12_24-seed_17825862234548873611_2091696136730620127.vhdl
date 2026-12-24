-- Seed: 17825862234548873611,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (ijyo : inout std_logic_vector(1 downto 1); lgrwtjqi : in real; bkfuut : inout time; nsghonbdg : inout string(2 to 5));
end s;

architecture o of s is
  
begin
  -- Single-driven assignments
  nsghonbdg <= ('j', 'r', 'm', 'f');
  
  -- Multi-driven assignments
  ijyo <= ijyo;
  ijyo <= ijyo;
  ijyo <= ijyo;
end o;

library ieee;
use ieee.std_logic_1164.all;

entity xgiux is
  port (pjcdqrfbjn : buffer std_logic; o : in bit; zejjitghgg : inout boolean; wkgftf : linkage integer);
end xgiux;

architecture hr of xgiux is
  
begin
  -- Single-driven assignments
  zejjitghgg <= FALSE;
  
  -- Multi-driven assignments
  pjcdqrfbjn <= pjcdqrfbjn;
  pjcdqrfbjn <= 'Z';
end hr;

library ieee;
use ieee.std_logic_1164.all;

entity ydata is
  port (ddtnxcck : inout std_logic_vector(4 to 0); pmjwqob : out std_logic; hncbha : buffer time; zloxwjut : in std_logic);
end ydata;

library ieee;
use ieee.std_logic_1164.all;

architecture iq of ydata is
  signal qdfr : string(2 to 5);
  signal bpouirqxsh : time;
  signal fslqyph : string(2 to 5);
  signal i : time;
  signal mqvexdm : real;
  signal orfdr : std_logic_vector(1 downto 1);
begin
  ouffudo : entity work.s
    port map (ijyo => orfdr, lgrwtjqi => mqvexdm, bkfuut => i, nsghonbdg => fslqyph);
  tmjhpl : entity work.s
    port map (ijyo => orfdr, lgrwtjqi => mqvexdm, bkfuut => bpouirqxsh, nsghonbdg => qdfr);
  
  -- Single-driven assignments
  hncbha <= 16#7# ns;
  mqvexdm <= mqvexdm;
  
  -- Multi-driven assignments
  ddtnxcck <= ddtnxcck;
  pmjwqob <= zloxwjut;
  pmjwqob <= 'W';
  ddtnxcck <= ddtnxcck;
end iq;

entity hifrezpae is
  port (dp : buffer boolean);
end hifrezpae;

library ieee;
use ieee.std_logic_1164.all;

architecture nxbkvkcn of hifrezpae is
  signal lrzzwqlq : integer;
  signal qdzgmwb : boolean;
  signal zcpe : bit;
  signal eufj : time;
  signal trtgioobgg : std_logic;
  signal fh : std_logic_vector(4 to 0);
  signal rntgjozbf : integer;
  signal mfhudgvwv : bit;
  signal nexsqdugu : std_logic;
begin
  mydjzq : entity work.xgiux
    port map (pjcdqrfbjn => nexsqdugu, o => mfhudgvwv, zejjitghgg => dp, wkgftf => rntgjozbf);
  hl : entity work.ydata
    port map (ddtnxcck => fh, pmjwqob => trtgioobgg, hncbha => eufj, zloxwjut => nexsqdugu);
  i : entity work.xgiux
    port map (pjcdqrfbjn => nexsqdugu, o => zcpe, zejjitghgg => qdzgmwb, wkgftf => lrzzwqlq);
  
  -- Single-driven assignments
  mfhudgvwv <= '1';
end nxbkvkcn;



-- Seed after: 9203803000948120081,2091696136730620127
