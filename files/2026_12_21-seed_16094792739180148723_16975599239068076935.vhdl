-- Seed: 16094792739180148723,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity yxmzmpz is
  port (hjyqfwwlkc : in time; ep : buffer time_vector(0 downto 1); dmtmsgwvct : inout std_logic; pkqcw : inout std_logic);
end yxmzmpz;

architecture mhcrsvxvch of yxmzmpz is
  
begin
  -- Multi-driven assignments
  pkqcw <= pkqcw;
  dmtmsgwvct <= '-';
  pkqcw <= pkqcw;
  pkqcw <= pkqcw;
end mhcrsvxvch;

entity xutvk is
  port (hxynjb : linkage bit_vector(3 to 4); jkugwwyd : inout real);
end xutvk;

library ieee;
use ieee.std_logic_1164.all;

architecture vihhcqjztd of xutvk is
  signal kmylg : std_logic;
  signal fgpa : time_vector(0 downto 1);
  signal lwhltdvgk : std_logic;
  signal pyjmutlrw : std_logic;
  signal rjbemy : time_vector(0 downto 1);
  signal fdps : time;
  signal rihod : std_logic;
  signal tu : time_vector(0 downto 1);
  signal aorrj : time;
begin
  d : entity work.yxmzmpz
    port map (hjyqfwwlkc => aorrj, ep => tu, dmtmsgwvct => rihod, pkqcw => rihod);
  fti : entity work.yxmzmpz
    port map (hjyqfwwlkc => fdps, ep => rjbemy, dmtmsgwvct => pyjmutlrw, pkqcw => lwhltdvgk);
  jgb : entity work.yxmzmpz
    port map (hjyqfwwlkc => aorrj, ep => fgpa, dmtmsgwvct => rihod, pkqcw => kmylg);
  
  -- Single-driven assignments
  jkugwwyd <= 16#A7351.E5#;
  
  -- Multi-driven assignments
  rihod <= 'U';
  kmylg <= rihod;
  kmylg <= pyjmutlrw;
end vihhcqjztd;

library ieee;
use ieee.std_logic_1164.all;

entity xrnqfnd is
  port (ffspywsvzu : out character; uzqaogdpex : linkage severity_level; zrbujseox : buffer std_logic_vector(1 to 4));
end xrnqfnd;

library ieee;
use ieee.std_logic_1164.all;

architecture janeko of xrnqfnd is
  signal h : real;
  signal nobvbbt : bit_vector(3 to 4);
  signal krqg : time_vector(0 downto 1);
  signal iupdoaozjd : time;
  signal ihrspgba : real;
  signal lojxvk : bit_vector(3 to 4);
  signal nwfqkwx : std_logic;
  signal lgzgjgalmh : time_vector(0 downto 1);
  signal t : time;
begin
  qlpbpwxblw : entity work.yxmzmpz
    port map (hjyqfwwlkc => t, ep => lgzgjgalmh, dmtmsgwvct => nwfqkwx, pkqcw => nwfqkwx);
  huaxeeo : entity work.xutvk
    port map (hxynjb => lojxvk, jkugwwyd => ihrspgba);
  oppqhg : entity work.yxmzmpz
    port map (hjyqfwwlkc => iupdoaozjd, ep => krqg, dmtmsgwvct => nwfqkwx, pkqcw => nwfqkwx);
  ufkivd : entity work.xutvk
    port map (hxynjb => nobvbbt, jkugwwyd => h);
  
  -- Single-driven assignments
  iupdoaozjd <= t;
  t <= t;
  ffspywsvzu <= 'n';
  
  -- Multi-driven assignments
  zrbujseox <= ('L', 'H', 'Z', 'X');
end janeko;



-- Seed after: 5349413682430994358,16975599239068076935
