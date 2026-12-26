-- Seed: 18148137221383014217,4483133019030050441

entity ndarwuu is
  port (rgpmhnu : in integer_vector(2 to 2); kirmzl : out bit_vector(2 downto 4));
end ndarwuu;

architecture trvzzkjas of ndarwuu is
  
begin
  -- Single-driven assignments
  kirmzl <= kirmzl;
end trvzzkjas;

library ieee;
use ieee.std_logic_1164.all;

entity gxzmm is
  port (jnhec : out integer; xfwmlaqyyh : buffer std_logic_vector(0 to 2); wnt : out bit_vector(4 to 0));
end gxzmm;

architecture xjexvww of gxzmm is
  signal taasww : bit_vector(2 downto 4);
  signal wg : integer_vector(2 to 2);
begin
  di : entity work.ndarwuu
    port map (rgpmhnu => wg, kirmzl => taasww);
end xjexvww;

entity dfrjeqrm is
  port (nwjrk : inout string(4 downto 5); ogks : out time; jwcivvtwsk : buffer time);
end dfrjeqrm;

library ieee;
use ieee.std_logic_1164.all;

architecture ekdaujgzyk of dfrjeqrm is
  signal erd : bit_vector(4 to 0);
  signal ylhhucaikn : std_logic_vector(0 to 2);
  signal ygbchdfz : integer;
  signal nyvniarpkf : bit_vector(2 downto 4);
  signal vybojdyebn : bit_vector(2 downto 4);
  signal fmhmmtw : integer_vector(2 to 2);
begin
  t : entity work.ndarwuu
    port map (rgpmhnu => fmhmmtw, kirmzl => vybojdyebn);
  onvbg : entity work.ndarwuu
    port map (rgpmhnu => fmhmmtw, kirmzl => nyvniarpkf);
  rfqv : entity work.gxzmm
    port map (jnhec => ygbchdfz, xfwmlaqyyh => ylhhucaikn, wnt => erd);
  
  -- Single-driven assignments
  jwcivvtwsk <= 2#00# ms;
  ogks <= jwcivvtwsk;
  nwjrk <= "";
  fmhmmtw <= (others => 442);
  
  -- Multi-driven assignments
  ylhhucaikn <= ylhhucaikn;
  ylhhucaikn <= ylhhucaikn;
end ekdaujgzyk;



-- Seed after: 8643205593398590503,4483133019030050441
