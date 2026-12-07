-- Seed: 323419639196834759,7483803100266808925

entity sjjmlev is
  port (iqcgvcgf : out time; pvniucz : out time);
end sjjmlev;

architecture ufhru of sjjmlev is
  
begin
  -- Single-driven assignments
  pvniucz <= iqcgvcgf;
  iqcgvcgf <= 8#3# us;
end ufhru;

entity xild is
  port (tzwt : linkage time; kgmhe : in real; u : buffer string(2 downto 4));
end xild;

architecture chumjdyf of xild is
  signal hjd : time;
  signal hy : time;
  signal hfidql : time;
  signal f : time;
begin
  pwcnsno : entity work.sjjmlev
    port map (iqcgvcgf => f, pvniucz => hfidql);
  wqbhixf : entity work.sjjmlev
    port map (iqcgvcgf => hy, pvniucz => hjd);
  
  -- Single-driven assignments
  u <= "";
end chumjdyf;

entity wql is
  port (f : buffer real);
end wql;

architecture dy of wql is
  signal lygkiocskw : time;
  signal c : time;
  signal qopoywamnh : time;
  signal vhirurf : time;
  signal ylh : time;
  signal kqkoquwdhm : time;
  signal qsucpldblg : string(2 downto 4);
  signal psu : time;
begin
  tfwwthenk : entity work.xild
    port map (tzwt => psu, kgmhe => f, u => qsucpldblg);
  bdhvmstv : entity work.sjjmlev
    port map (iqcgvcgf => kqkoquwdhm, pvniucz => ylh);
  nxtavaaev : entity work.sjjmlev
    port map (iqcgvcgf => vhirurf, pvniucz => qopoywamnh);
  lfjvmvmyhs : entity work.sjjmlev
    port map (iqcgvcgf => c, pvniucz => lygkiocskw);
  
  -- Single-driven assignments
  f <= f;
end dy;



-- Seed after: 6361142685974279220,7483803100266808925
