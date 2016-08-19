    paraG (\ xL xfv43 t373 ->
             if xL == (LConst "top") then
               (paraG (\ xL xfv44 t15 ->
                         if xL == (LConst "Customer") then
                           (paraG (\ xL xorder t7 ->
                                     if xL == (LConst "orderRef") then
                                       (LConst "top") >: xorder
                                     else
                                       end)) xfv44
                         else
                           end)) xfv43
             else
               end) (paraG (\ xL36 xcustomer t367 ->
                              if xL36 == (LConst "top") then
                                xL36 >: ((paraG (\ xL38 xfv1 t67 ->
                                                   if xL38 == (LConst "Customer") then
                                                     xL38 >: ((paraG (\ xL40 xorder t57 ->
                                                                        if xL40 == (LConst "orderRef") then
                                                                          ifM
                                                                          (isEmptyG ((paraG (\ xL xorderInf t26 ->
                                                                                               if xL == (LConst "CustomerOrder") then
                                                                                                 (LConst "orderRef") >: end
                                                                                               else
                                                                                                 end)) xorder))
                                                                          (xL40 >: xorder)
                                                                          (xL40 >: ((paraG (\ xL xorderInf t45 ->
                                                                                              if xL == (LConst "CustomerOrder") then
                                                                                                (LConst "Order") >: (unionsG [unionsG [(LConst "stereotype") >: (LConst "String") >: (LString "complexType") >: end,
                                                                                                                                       (LConst "customerRef") >: xcustomer],
                                                                                                                              xorderInf])
                                                                                              else
                                                                                                end)) xorder))
                                                                        else
                                                                          xL40 >: xorder)) xfv1)
                                                   else
                                                     xL38 >: xfv1)) xcustomer)
                              else
                                xL36 >: xcustomer) (paraG (\ xL28 xfv25 t361 ->
                                                             if xL28 == (LConst "top") then
                                                               xL28 >: ((paraG (\ xL30 xfv26 t185 ->
                                                                                  if xL30 == (LConst "Customer") then
                                                                                    xL30 >: ((paraG (\ xL32 xadd t175 ->
                                                                                                       if xL32 == (LConst "addRef") then
                                                                                                         ifM
                                                                                                         (isEmptyG ((paraG (\ xL xfv4 t112 ->
                                                                                                                              if xL == (LConst "CustomerAddress") then
                                                                                                                                (paraG (\ xL xtype t104 ->
                                                                                                                                          if xL == (LConst "type") then
                                                                                                                                            (paraG (\ xL xfv2 t96 ->
                                                                                                                                                      if xL == (LConst "CustomerAddress") then
                                                                                                                                                        (paraG (\ xL xfv3 t88 ->
                                                                                                                                                                  if xL == (LConst "maddRef") then
                                                                                                                                                                    (paraG (\ xL xmadd t80 ->
                                                                                                                                                                              if xL == (LConst "MasterAddress") then
                                                                                                                                                                                (LConst "addRef") >: end
                                                                                                                                                                              else
                                                                                                                                                                                end)) xfv3
                                                                                                                                                                  else
                                                                                                                                                                    end)) xfv2
                                                                                                                                                      else
                                                                                                                                                        end)) xadd
                                                                                                                                          else
                                                                                                                                            end)) xfv4
                                                                                                                              else
                                                                                                                                end)) xadd))
                                                                                                         (xL32 >: xadd)
                                                                                                         (xL32 >: ((paraG (\ xL xfv4 t163 ->
                                                                                                                             if xL == (LConst "CustomerAddress") then
                                                                                                                               (paraG (\ xL xtype t155 ->
                                                                                                                                         if xL == (LConst "type") then
                                                                                                                                           (paraG (\ xL xfv2 t147 ->
                                                                                                                                                     if xL == (LConst "CustomerAddress") then
                                                                                                                                                       (paraG (\ xL xfv3 t139 ->
                                                                                                                                                                 if xL == (LConst "maddRef") then
                                                                                                                                                                   (paraG (\ xL xmadd t131 ->
                                                                                                                                                                             if xL == (LConst "MasterAddress") then
                                                                                                                                                                               (LConst "Address") >: (unionsG [(LConst "type") >: xtype,
                                                                                                                                                                                                               (LConst "stereotype") >: (LConst "String") >: (LString "simpleType") >: end,
                                                                                                                                                                                                               xmadd])
                                                                                                                                                                             else
                                                                                                                                                                               end)) xfv3
                                                                                                                                                                 else
                                                                                                                                                                   end)) xfv2
                                                                                                                                                     else
                                                                                                                                                       end)) xadd
                                                                                                                                         else
                                                                                                                                           end)) xfv4
                                                                                                                             else
                                                                                                                               end)) xadd))
                                                                                                       else
                                                                                                         xL32 >: xadd)) xfv26)
                                                                                  else
                                                                                    xL30 >: xfv26)) xfv25)
                                                             else
                                                               xL28 >: xfv25) (paraG (\ xL20 xfv18 t355 ->
                                                                                        if xL20 == (LConst "top") then
                                                                                          xL20 >: ((paraG (\ xL22 xcustomer2 t262 ->
                                                                                                             if xL22 == (LConst "Customer") then
                                                                                                               ifM
                                                                                                               (isEmptyG ((paraG (\ xL xfv5 t214 ->
                                                                                                                                    if xL == (LConst "name") then
                                                                                                                                      (paraG (\ xL xfv6 t206 ->
                                                                                                                                                if xL == (LConst "String") then
                                                                                                                                                  (paraG (\ xL xanyv7 t198 ->
                                                                                                                                                            if xL == (LString "Sato") then
                                                                                                                                                              (LConst "Customer") >: end
                                                                                                                                                            else
                                                                                                                                                              end)) xfv6
                                                                                                                                                else
                                                                                                                                                  end)) xfv5
                                                                                                                                    else
                                                                                                                                      end)) xcustomer2))
                                                                                                               (xL22 >: xcustomer2)
                                                                                                               (xL22 >: ((paraG (\ xL xfv5 t250 ->
                                                                                                                                   if xL == (LConst "name") then
                                                                                                                                     (paraG (\ xL xfv6 t242 ->
                                                                                                                                               if xL == (LConst "String") then
                                                                                                                                                 (paraG (\ xL xanyv7 t234 ->
                                                                                                                                                           if xL == (LString "Sato") then
                                                                                                                                                             unionsG [xcustomer2,
                                                                                                                                                                      (LConst "id") >: (LConst "Integer") >: (LInt 2) >: end,
                                                                                                                                                                      (LConst "stereotype") >: (LConst "String") >: (LString "complexType") >: end]
                                                                                                                                                           else
                                                                                                                                                             end)) xfv6
                                                                                                                                               else
                                                                                                                                                 end)) xfv5
                                                                                                                                   else
                                                                                                                                     end)) xcustomer2))
                                                                                                             else
                                                                                                               xL22 >: xcustomer2)) xfv18)
                                                                                        else
                                                                                          xL20 >: xfv18) ((paraG (\ xL13 xfv11 t349 ->
                                                                                                                    if xL13 == (LConst "top") then
                                                                                                                      xL13 >: ((paraG (\ xL15 xcustomer1 t339 ->
                                                                                                                                         if xL15 == (LConst "Customer") then
                                                                                                                                           ifM
                                                                                                                                           (isEmptyG ((paraG (\ xL xfv8 t291 ->
                                                                                                                                                                if xL == (LConst "name") then
                                                                                                                                                                  (paraG (\ xL xfv9 t283 ->
                                                                                                                                                                            if xL == (LConst "String") then
                                                                                                                                                                              (paraG (\ xL xanyv10 t275 ->
                                                                                                                                                                                        if xL == (LString "Tanaka") then
                                                                                                                                                                                          (LConst "Customer") >: end
                                                                                                                                                                                        else
                                                                                                                                                                                          end)) xfv9
                                                                                                                                                                            else
                                                                                                                                                                              end)) xfv8
                                                                                                                                                                else
                                                                                                                                                                  end)) xcustomer1))
                                                                                                                                           (xL15 >: xcustomer1)
                                                                                                                                           (xL15 >: ((paraG (\ xL xfv8 t327 ->
                                                                                                                                                               if xL == (LConst "name") then
                                                                                                                                                                 (paraG (\ xL xfv9 t319 ->
                                                                                                                                                                           if xL == (LConst "String") then
                                                                                                                                                                             (paraG (\ xL xanyv10 t311 ->
                                                                                                                                                                                       if xL == (LString "Tanaka") then
                                                                                                                                                                                         unionsG [xcustomer1,
                                                                                                                                                                                                  (LConst "id") >: (LConst "Integer") >: (LInt 1) >: end,
                                                                                                                                                                                                  (LConst "stereotype") >: (LConst "String") >: (LString "complexType") >: end]
                                                                                                                                                                                       else
                                                                                                                                                                                         end)) xfv9
                                                                                                                                                                           else
                                                                                                                                                                             end)) xfv8
                                                                                                                                                               else
                                                                                                                                                                 end)) xcustomer1))
                                                                                                                                         else
                                                                                                                                           xL15 >: xcustomer1)) xfv11)
                                                                                                                    else
                                                                                                                      xL13 >: xfv11)) xdb))))
