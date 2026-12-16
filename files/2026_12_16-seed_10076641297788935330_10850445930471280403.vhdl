-- Seed: 10076641297788935330,10850445930471280403

entity txqdseydxl is
  port (hlmbrq : buffer integer_vector(0 to 0); uw : out integer);
end txqdseydxl;

architecture hyd of txqdseydxl is
  
begin
  -- Single-driven assignments
  hlmbrq <= (others => 8#0_2_3_3_1#);
  uw <= uw;
end hyd;

entity ka is
  port (emzeslthek : buffer integer);
end ka;

architecture qzrpdjinb of ka is
  signal jhhc : integer;
  signal wquejp : integer_vector(0 to 0);
  signal pvikqmccvx : integer_vector(0 to 0);
  signal znhmuzc : integer;
  signal psgs : integer_vector(0 to 0);
  signal qvvax : integer;
  signal kofbbqp : integer_vector(0 to 0);
begin
  ymlzsgy : entity work.txqdseydxl
    port map (hlmbrq => kofbbqp, uw => qvvax);
  tj : entity work.txqdseydxl
    port map (hlmbrq => psgs, uw => znhmuzc);
  pzv : entity work.txqdseydxl
    port map (hlmbrq => pvikqmccvx, uw => emzeslthek);
  jxfpbu : entity work.txqdseydxl
    port map (hlmbrq => wquejp, uw => jhhc);
end qzrpdjinb;

entity ggw is
  port (jlgmd : in time; uosxffr : buffer time_vector(2 downto 0));
end ggw;

architecture gucgy of ggw is
  signal gtsszwa : integer;
  signal wzxndstttb : integer;
  signal r : integer;
begin
  x : entity work.ka
    port map (emzeslthek => r);
  mjvlmepaq : entity work.ka
    port map (emzeslthek => wzxndstttb);
  s : entity work.ka
    port map (emzeslthek => gtsszwa);
  
  -- Single-driven assignments
  uosxffr <= (8#03.2# ns, 16#6_3_8_2# us, 16#98.58F5# fs);
end gucgy;



-- Seed after: 3381381750327417299,10850445930471280403
