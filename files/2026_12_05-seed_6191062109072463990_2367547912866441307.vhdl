-- Seed: 6191062109072463990,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity syr is
  port (vwu : linkage real; pkfrzb : out std_logic; sfmykqnds : buffer time; ajyvefb : in real);
end syr;

architecture ub of syr is
  
begin
  -- Single-driven assignments
  sfmykqnds <= 16#5B# ps;
  
  -- Multi-driven assignments
  pkfrzb <= 'H';
end ub;

entity kmnp is
  port (a : buffer real; whw : inout boolean_vector(1 to 0));
end kmnp;

library ieee;
use ieee.std_logic_1164.all;

architecture eozhj of kmnp is
  signal vfsrrky : real;
  signal vkylcee : time;
  signal zmlesiwzrp : std_logic;
  signal oomhx : real;
  signal tnom : real;
  signal rdo : time;
  signal uwscoqo : std_logic;
  signal kzuc : real;
  signal rmyct : time;
  signal d : real;
  signal n : time;
  signal wxzsszucs : std_logic;
begin
  ffojivrrau : entity work.syr
    port map (vwu => a, pkfrzb => wxzsszucs, sfmykqnds => n, ajyvefb => a);
  o : entity work.syr
    port map (vwu => d, pkfrzb => wxzsszucs, sfmykqnds => rmyct, ajyvefb => kzuc);
  lqi : entity work.syr
    port map (vwu => kzuc, pkfrzb => uwscoqo, sfmykqnds => rdo, ajyvefb => tnom);
  gro : entity work.syr
    port map (vwu => oomhx, pkfrzb => zmlesiwzrp, sfmykqnds => vkylcee, ajyvefb => vfsrrky);
  
  -- Single-driven assignments
  tnom <= 2#0001.1_0_0_1#;
  whw <= whw;
  
  -- Multi-driven assignments
  wxzsszucs <= wxzsszucs;
  uwscoqo <= 'Z';
end eozhj;



-- Seed after: 18115563316776333489,2367547912866441307
