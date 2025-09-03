Program concentracao_menor_que_1por10E6
    character(5)::resposta!se é acido ou base
    character(2)::respostaK!se Ka ou Kb
    character(4)::resposta2!se é mono ou poliprotico
    character(3)::resposta3!se sim ou nao
    integer::vezes
    real(16)::KW
    real::Ka,Ka2,Kb,Kb2,Kb3,Kb4,concentracao,x1,x2,x3,x4,x5,PH,POH
    print*,"A substancia e um acido ou uma base?"
    read*,resposta
    Kw=10**(-14)
    if (resposta=="acido")then
        print*,"O acido e mono ou poliprotico?"
        print*,"Obs:responda mono ou poli."
        read*,resposta2
        if (resposta2=="mono") then
            print*,"Qual o valor da concentracao?"
            read*,concentracao
            print*,"Qual o valor do Ka?"
            read*,Ka
            x1=(-Ka+sqrt((Ka**2)+4*Ka*concentracao))/2
            x2=(-Ka-sqrt((Ka**2)+4*Ka*concentracao))/2
            print*,x1,"=x1 and x2=",x2
            if (x1>0) then
                PH=-log10(x1)
                POH=14-PH
                print*,"O Ph=",PH
                print*,"O POH=",POH
                print*,"A porcentagem de desprotonacao e:",x1/concentracao
            else
                PH=-log10(x2)
                POH=14-PH
                print*,"O PH=",PH
                print*,"O POH=",POH
                print*,"A porcentagem de desprotonacao e:",x2/concentracao
            end if
        else
            print*,"Acido sufurico?"
            read*,resposta3
            if (resposta3=="sim") then
                print*,"Qual o valor da concentracao?"
                read*,concentracao
                print*,concentracao
                print*,"Qual o valor do Ka2?"
                read*,Ka2
                print*,Ka2
                x1=(-(Ka2+concentracao)+sqrt(((Ka2+concentracao)**2)+4*Ka2*concentracao))/2
                x2=(-(Ka2+concentracao)-sqrt(((Ka2+concentracao)**2)+4*Ka2*concentracao))/2
                print*,"x1=",x1,"x2=",x2
                if (x1>0) then
                    PH=-log10(x1+concentracao)
                    POH=14-PH
                    print*,"O valor do pH:"
                    print 1, PH
                    print*,"-------"
                    print*,"O valor do pOH:"
                    print 1, POH
                    1 format (f5.2)
                    print*,"A porcentagem de desprotonacao e:",(x1+concentracao)/concentracao
                else
                    PH=-log10(x2+concentracao)
                    POH=14-PH
                    print*,"O valor do pH:"
                    print 2,PH
                    print*,"O valor do pOH"
                    print 2,POH
                    2 format (f5.2)
                    print*,"A porcentagem de desprotonacao e:",(x2+concentracao)/concentracao
                end if
            else
                print*,"Qual o valor da concentracao?"
                read*,concentracao
                print*,"Qual o valor do Ka?"
                read*,Ka
                x1=(-Ka+sqrt((Ka**2)+4*Ka*concentracao))/2
                x2=(-Ka-sqrt((Ka**2)+4*Ka*concentracao))/2
                print*,x1,"=x1 and x2=",x2
                if (x1>0) then
                    PH=-log10(x1)
                    POH=14-PH
                    print*,"O Ph=",PH
                    print*,"O POH=",POH
                    print*,"A porcentagem de desprotonacao e:",x1/concentracao
                else
                    PH=-log10(x2)
                    POH=14-PH
                    print*,"O PH=",PH
                    print*,"O POH=",POH
                    print*,"A porcentagem de desprotonacao e:",x2/concentracao
                end if
            end if
        end if
    else
        if (resposta=="base")then
            print*,"A base e mono ou poliprotica?"
            read*,resposta2
            if (resposta2=="mono") then
                print*,"Qual o valor da concentracao?"
                read*,concentracao
                print*,"Qual o valor do Kb?"
                read*,Kb
                x1=(-Kb+sqrt((Kb**2)+4*Kb*concentracao))/2
                x2=(-Kb-sqrt((Kb**2)+4*Kb*concentracao))/2
                print*,x1,"=x1 and x2=",x2
                if (x1>0) then
                    POH=-log10(x1)
                    PH=14-POH
                    print*,"O Ph=",PH
                    print*,"O POH=",POH
                    print*,"A porcentagem de desprotonacao e:",x1/concentracao
                else
                    POH=-log10(x2)
                    PH=14-POH
                    print*,"O Ph=",PH
                    print*,"O POH=",POH
                    print*,"A porcentagem de desprotonacao e:",x2/concentracao
                end if
            else
                print*,"Qual o valor da concentracao?"
                read*,concentracao
                print*,"Quantas vezes a base se ioniza?"
                read*,vezes
                if (vezes==1)then
                    print*,"Qual o valor do Kb?"
                    read*,Kb
                    x1=(-Kb+sqrt((Kb**2)+4*Kb*concentracao))/2
                    x2=(-Kb-sqrt((Kb**2)+4*Kb*concentracao))/2
                    print*,x1,"=x1 and x2=",x2
                    if (x1>0) then
                        POH=-log10(x1)
                        PH=14-POH
                        print*,"O Ph=",PH
                        print*,"O POH=",POH
                        print*,"A porcentagem de desprotonacao e:",x1/concentracao
                    else
                        POH=-log10(x2)
                        PH=14-POH
                        print*,"O Ph=",PH
                        print*,"O POH=",POH
                        print*,"A porcentagem de desprotonacao e:",x2/concentracao
                    end if
                else
                    if(vezes==2)then
                        print*,"Qual o valor do Kb e Kb2?"
                        read*,Kb,Kb2
                        x1=(-Kb+sqrt((Kb**2)+4*Kb*concentracao))/2
                        x3=(-Kb2+sqrt((Kb2**2)+4*Kb2*x1))/2
                        POH=-log10(x1+x3)
                        PH=14-POH
                        print*,"O Ph=",PH
                        print*,"O POH=",POH
                        print*,"A porcentagem de desprotonacao e:",(x1+x3)/concentracao
                    else
                        if (vezes==3) then
                            print*,"Qual o valor do Kb, Kb2 e Kb3?"
                            read*,Kb,Kb2,Kb3
                            x1=(-Kb+sqrt((Kb**2)+4*Kb*concentracao))/2
                            x3=(-Kb2+sqrt((Kb2**2)+4*Kb2*x1))/2
                            x4=(-Kb3+sqrt((Kb3**2)+4*Kb3*x3))/2
                            POH=-log10(x1+x3+x4)
                            PH=14-POH
                            print*,"O Ph=",PH
                            print*,"O POH=",POH
                            print*,"A porcentagem de desprotonacao e:",(x1+x3+x4)/concentracao
                        else
                            if (vezes==4) then
                                print*,"Qual o valor do Kb, Kb2, Kb3 e Kb4?"
                                read*,Kb,Kb2,Kb3,Kb4
                                x1=(-Kb+sqrt((Kb**2)+4*Kb*concentracao))/2
                                x3=(-Kb2+sqrt((Kb2**2)+4*Kb2*x1))/2
                                x4=(-Kb3+sqrt((Kb3**2)+4*Kb3*x3))/2
                                x5=(-Kb4+sqrt((Kb4**2)+4*Kb4*x4))/2
                                POH=-log10(x1+x3+x4+x5)
                                PH=14-POH
                                print*,"O Ph=",PH
                                print*,"O POH=",POH
                                print*,"A porcentagem de desprotonacao e:",(x1+x3+x4+x5)/concentracao
                            else
                                print*,"Nao existe."
                            end if
                        end if
                    end if
                end if
            end if
        else
            print*,"Tipo nao reconhecido."
        end if
    end if
End Program concentracao_menor_que_1por10E6
