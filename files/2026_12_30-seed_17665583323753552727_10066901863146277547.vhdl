-- Seed: 17665583323753552727,10066901863146277547

entity lmxmiwu is
  port (zavinv : linkage real; cvbyvwhjgm : in time; zimkbenfe : buffer real; qljt : in real);
end lmxmiwu;

architecture yhlqz of lmxmiwu is
  
begin
  
end yhlqz;

entity v is
  port (wted : linkage bit_vector(0 downto 2));
end v;

architecture sscaolp of v is
  signal mz : real;
  signal m : time;
  signal jqirdy : real;
  signal tmimnnonlc : time;
  signal rpyjrxc : real;
  signal dzphnincfg : real;
  signal uhsmykrhs : real;
  signal ttqwbtthpo : time;
  signal dg : real;
  signal bjpm : real;
  signal d : real;
  signal yiaj : time;
  signal hjaenbatu : real;
begin
  exmeg : entity work.lmxmiwu
    port map (zavinv => hjaenbatu, cvbyvwhjgm => yiaj, zimkbenfe => d, qljt => bjpm);
  ejelbxo : entity work.lmxmiwu
    port map (zavinv => dg, cvbyvwhjgm => ttqwbtthpo, zimkbenfe => uhsmykrhs, qljt => dzphnincfg);
  pyfrgo : entity work.lmxmiwu
    port map (zavinv => rpyjrxc, cvbyvwhjgm => tmimnnonlc, zimkbenfe => dzphnincfg, qljt => dzphnincfg);
  wwqfya : entity work.lmxmiwu
    port map (zavinv => jqirdy, cvbyvwhjgm => m, zimkbenfe => bjpm, qljt => mz);
  
  -- Single-driven assignments
  ttqwbtthpo <= ttqwbtthpo;
  m <= 0_3_0_1_3 ps;
  tmimnnonlc <= yiaj;
  yiaj <= 2#1.0_0# ms;
  mz <= 2_0.4;
end sscaolp;

library ieee;
use ieee.std_logic_1164.all;

entity jndzc is
  port (qyxmutecfq : buffer integer; umjzlnjkla : out bit_vector(0 downto 3); kydxptk : linkage std_logic);
end jndzc;

architecture z of jndzc is
  
begin
  -- Single-driven assignments
  umjzlnjkla <= (others => '0');
  qyxmutecfq <= 310;
end z;

entity mgpsnnx is
  port (f : linkage integer; zy : buffer real);
end mgpsnnx;

library ieee;
use ieee.std_logic_1164.all;

architecture zstixb of mgpsnnx is
  signal cihqfrata : real;
  signal iws : time;
  signal yxwwabmgx : real;
  signal nnlyuur : time;
  signal tvubhy : real;
  signal tbbqktlmcb : std_logic;
  signal oa : bit_vector(0 downto 3);
  signal qzdjahg : integer;
  signal jdqvroi : std_logic;
  signal epmpcve : bit_vector(0 downto 3);
  signal zyhfoumu : integer;
begin
  dnbnrlu : entity work.jndzc
    port map (qyxmutecfq => zyhfoumu, umjzlnjkla => epmpcve, kydxptk => jdqvroi);
  gyyreefk : entity work.jndzc
    port map (qyxmutecfq => qzdjahg, umjzlnjkla => oa, kydxptk => tbbqktlmcb);
  hsblmlmfct : entity work.lmxmiwu
    port map (zavinv => tvubhy, cvbyvwhjgm => nnlyuur, zimkbenfe => zy, qljt => yxwwabmgx);
  opuwrnmlz : entity work.lmxmiwu
    port map (zavinv => yxwwabmgx, cvbyvwhjgm => iws, zimkbenfe => cihqfrata, qljt => zy);
  
  -- Single-driven assignments
  nnlyuur <= 8#3_2_0_5.33# ps;
  
  -- Multi-driven assignments
  jdqvroi <= 'H';
  tbbqktlmcb <= 'Z';
end zstixb;



-- Seed after: 17536201162930541747,10066901863146277547
