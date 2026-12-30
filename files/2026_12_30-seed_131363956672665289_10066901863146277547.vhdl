-- Seed: 131363956672665289,10066901863146277547

entity wywbipm is
  port (tqjlir : inout time; qddhfxyv : inout time_vector(2 to 2); taefeyiy : out boolean_vector(2 to 0));
end wywbipm;

architecture ukaooqd of wywbipm is
  
begin
  -- Single-driven assignments
  taefeyiy <= (others => TRUE);
  tqjlir <= 8#27054.560# ps;
  qddhfxyv <= qddhfxyv;
end ukaooqd;

entity wudvq is
  port (dcs : out real; iiaosasq : buffer boolean; covwasdv : out integer; bhratp : inout time);
end wudvq;

architecture igv of wudvq is
  
begin
  -- Single-driven assignments
  covwasdv <= covwasdv;
  dcs <= dcs;
  iiaosasq <= TRUE;
  bhratp <= bhratp;
end igv;

entity rsnwwqzd is
  port (xa : linkage boolean_vector(2 downto 2); ohjigjhg : out integer);
end rsnwwqzd;

architecture psytnmwjaj of rsnwwqzd is
  signal qr : boolean_vector(2 to 0);
  signal n : time_vector(2 to 2);
  signal tvnyyt : time;
  signal ziet : boolean_vector(2 to 0);
  signal qiocbsfwv : time_vector(2 to 2);
  signal xcxzq : time;
begin
  hjbjqrcxps : entity work.wywbipm
    port map (tqjlir => xcxzq, qddhfxyv => qiocbsfwv, taefeyiy => ziet);
  xzmoytpje : entity work.wywbipm
    port map (tqjlir => tvnyyt, qddhfxyv => n, taefeyiy => qr);
  
  -- Single-driven assignments
  ohjigjhg <= 16#9_2_7_C#;
end psytnmwjaj;

entity otlmehvnv is
  port (vwkkhph : buffer bit; duib : buffer real_vector(2 to 4));
end otlmehvnv;

architecture tsvg of otlmehvnv is
  signal dzkl : integer;
  signal kr : boolean_vector(2 downto 2);
  signal th : time;
  signal biqcqdsby : integer;
  signal bemqldnr : boolean;
  signal rqrbzlvk : real;
begin
  iz : entity work.wudvq
    port map (dcs => rqrbzlvk, iiaosasq => bemqldnr, covwasdv => biqcqdsby, bhratp => th);
  v : entity work.rsnwwqzd
    port map (xa => kr, ohjigjhg => dzkl);
  
  -- Single-driven assignments
  duib <= (2#00.00#, 2#0_0_1.0010#, 16#4.8_D_D_7#);
  vwkkhph <= '1';
end tsvg;



-- Seed after: 10515788800419607995,10066901863146277547
