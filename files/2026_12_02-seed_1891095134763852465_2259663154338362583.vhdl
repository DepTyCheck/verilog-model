-- Seed: 1891095134763852465,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity wfqsbpsg is
  port (ghc : out std_logic; urtsxjvixp : in time; ygmbl : inout real);
end wfqsbpsg;

architecture mhw of wfqsbpsg is
  
begin
  -- Single-driven assignments
  ygmbl <= ygmbl;
  
  -- Multi-driven assignments
  ghc <= ghc;
  ghc <= ghc;
  ghc <= ghc;
  ghc <= 'Z';
end mhw;

library ieee;
use ieee.std_logic_1164.all;

entity xoge is
  port (nhikduge : out std_logic; qjikc : buffer real);
end xoge;

architecture ltkd of xoge is
  signal ydkciuljzr : time;
begin
  ft : entity work.wfqsbpsg
    port map (ghc => nhikduge, urtsxjvixp => ydkciuljzr, ygmbl => qjikc);
  
  -- Single-driven assignments
  ydkciuljzr <= 4_2_0.1_0 us;
  
  -- Multi-driven assignments
  nhikduge <= nhikduge;
  nhikduge <= nhikduge;
  nhikduge <= nhikduge;
  nhikduge <= '-';
end ltkd;

library ieee;
use ieee.std_logic_1164.all;

entity tlqjvp is
  port (mgn : out real_vector(4 downto 0); kbht : linkage time_vector(3 to 3); ihnxp : inout bit; ykgayuvct : out std_logic_vector(3 downto 1));
end tlqjvp;

library ieee;
use ieee.std_logic_1164.all;

architecture fpkbhk of tlqjvp is
  signal sygsr : real;
  signal tlpjtz : std_logic;
  signal fc : real;
  signal uxvxzu : time;
  signal uzkhtblyv : std_logic;
begin
  gmd : entity work.wfqsbpsg
    port map (ghc => uzkhtblyv, urtsxjvixp => uxvxzu, ygmbl => fc);
  gyqrzpxuf : entity work.wfqsbpsg
    port map (ghc => tlpjtz, urtsxjvixp => uxvxzu, ygmbl => sygsr);
end fpkbhk;

entity gyl is
  port (edxnsnwk : out real);
end gyl;

library ieee;
use ieee.std_logic_1164.all;

architecture stsko of gyl is
  signal uzih : real;
  signal mtsmhpmt : time;
  signal bx : std_logic;
  signal nhfpvsfkr : bit;
  signal l : time_vector(3 to 3);
  signal i : real_vector(4 downto 0);
  signal juuuffhtt : std_logic_vector(3 downto 1);
  signal yrybu : bit;
  signal rbqo : time_vector(3 to 3);
  signal gtauswpbos : real_vector(4 downto 0);
begin
  wqsompqi : entity work.tlqjvp
    port map (mgn => gtauswpbos, kbht => rbqo, ihnxp => yrybu, ykgayuvct => juuuffhtt);
  lcl : entity work.tlqjvp
    port map (mgn => i, kbht => l, ihnxp => nhfpvsfkr, ykgayuvct => juuuffhtt);
  gbbltg : entity work.wfqsbpsg
    port map (ghc => bx, urtsxjvixp => mtsmhpmt, ygmbl => uzih);
  ynn : entity work.wfqsbpsg
    port map (ghc => bx, urtsxjvixp => mtsmhpmt, ygmbl => edxnsnwk);
  
  -- Single-driven assignments
  mtsmhpmt <= mtsmhpmt;
  
  -- Multi-driven assignments
  bx <= 'W';
  juuuffhtt <= "W-L";
  juuuffhtt <= juuuffhtt;
end stsko;



-- Seed after: 6379795238527683532,2259663154338362583
