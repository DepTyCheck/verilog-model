-- Seed: 15435636867323836423,5146137579538277371

entity xfj is
  port (j : buffer time_vector(3 to 2));
end xfj;

architecture gwslb of xfj is
  
begin
  -- Single-driven assignments
  j <= (others => 0 ns);
end gwslb;

entity kb is
  port (fr : in severity_level; yipt : buffer integer; bigygpvo : out integer);
end kb;

architecture budkwrme of kb is
  signal rkbyr : time_vector(3 to 2);
  signal z : time_vector(3 to 2);
  signal nlbzdivpdh : time_vector(3 to 2);
  signal zfhdhlwja : time_vector(3 to 2);
begin
  wx : entity work.xfj
    port map (j => zfhdhlwja);
  senxqx : entity work.xfj
    port map (j => nlbzdivpdh);
  tqofnc : entity work.xfj
    port map (j => z);
  zq : entity work.xfj
    port map (j => rkbyr);
end budkwrme;

entity elehlfn is
  port (dlco : inout time; iatjplqbx : out integer; xmofag : linkage time_vector(3 to 4));
end elehlfn;

architecture xbzxiowb of elehlfn is
  signal pulgltoft : time_vector(3 to 2);
  signal zrbpa : time_vector(3 to 2);
begin
  z : entity work.xfj
    port map (j => zrbpa);
  pc : entity work.xfj
    port map (j => pulgltoft);
  
  -- Single-driven assignments
  iatjplqbx <= iatjplqbx;
end xbzxiowb;

library ieee;
use ieee.std_logic_1164.all;

entity ziy is
  port (wczvrmig : linkage integer; cjzgjlu : out std_logic; jwsdox : buffer time);
end ziy;

architecture zlho of ziy is
  signal mfaagxsz : time_vector(3 to 2);
  signal vrcgmjx : time_vector(3 to 2);
  signal dyhpnyhu : time_vector(3 to 2);
  signal lgdhnlihe : integer;
  signal iahiner : integer;
  signal xpnbbaxm : severity_level;
begin
  tcpxbw : entity work.kb
    port map (fr => xpnbbaxm, yipt => iahiner, bigygpvo => lgdhnlihe);
  hvbvcj : entity work.xfj
    port map (j => dyhpnyhu);
  ycvprvlas : entity work.xfj
    port map (j => vrcgmjx);
  ch : entity work.xfj
    port map (j => mfaagxsz);
  
  -- Single-driven assignments
  xpnbbaxm <= FAILURE;
  jwsdox <= jwsdox;
  
  -- Multi-driven assignments
  cjzgjlu <= cjzgjlu;
  cjzgjlu <= '-';
  cjzgjlu <= cjzgjlu;
  cjzgjlu <= cjzgjlu;
end zlho;



-- Seed after: 1442659834817357331,5146137579538277371
